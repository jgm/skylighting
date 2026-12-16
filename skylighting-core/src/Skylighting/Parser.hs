{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TupleSections #-}
module Skylighting.Parser ( parseSyntaxDefinition
                          , parseSyntaxDefinitionFromText
                          , addSyntaxDefinition
                          , resolveKeywords
                          , missingIncludes
                          ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, toUpper)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Text.Read as TR
import qualified Data.Text.Encoding as TE
import Safe
import Skylighting.Regex
import Skylighting.Types
import System.FilePath
import Text.XML.Fast (Document(..), Element(..), Node(..), Prolog(..),
                      Doctype(..), parse, renderError,
                      attr, childrenNamed, children, toText)
import Control.Monad.Trans.Except
import Control.Monad.Error.Class
import Control.Monad.Identity
#if MIN_VERSION_mtl(2,3,0)
import Control.Monad
#endif

-- | Adds a syntax definition to a syntax map,
-- replacing any existing definition with the same name.
addSyntaxDefinition :: Syntax -> SyntaxMap -> SyntaxMap
addSyntaxDefinition syntax sm =
  sm{ smSyntaxes =
        M.insert name syntax (smSyntaxes sm)
    , smNameIndex =
        M.insert (T.toLower name) name (smNameIndex sm)
    , smShortnameIndex =
        M.insert (T.toLower $ sShortname syntax) name
          (M.filter (/= name) (smShortnameIndex sm))
    , smExtensionIndex =
        foldr (\e -> M.insertWith (++) (T.pack e) [name])
          (M.mapMaybe dropName (smExtensionIndex sm)) (sExtensions syntax)
    }
 where
  name = sName syntax
  dropName names = case filter (/= name) names of
                     [] -> Nothing
                     names' -> Just names'

-- | Scan a list of 'Syntax's and make sure that
-- `IncludeRules` never asks for a syntax not in this
-- list.  Produces a list of pairs where the first
-- element is the including syntax name and the second
-- element is the (missing) included syntax name.
-- This is intended for sanity checks to avoid run-time
-- errors.
missingIncludes :: [Syntax] -> [(Text, Text)]
missingIncludes syns = ordNub
  [(sName s, lang)
     | s <- syns
     , c <- M.elems (sContexts s)
     , IncludeRules (lang, _) <- map rMatcher (cRules c)
     , not (lang `Set.member` syntaxNames)]
   where syntaxNames = Set.fromList $ map sName syns

ordNub :: (Ord a) => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go s (x:xs) = if x `Set.member` s then go s xs
                                      else x : go (Set.insert x s) xs

standardDelims :: Set.Set Char
standardDelims = Set.fromList " \n\t.():!+,-<=>%&*/;?[]^{|}~\\"

defaultKeywordAttr :: KeywordAttr
defaultKeywordAttr = KeywordAttr { keywordCaseSensitive = True
                                 , keywordDelims = standardDelims }

vBool :: Bool -> Text -> Bool
vBool defaultVal value = case value of
                           "true"  -> True
                           "yes"   -> True
                           "1"     -> True
                           "false" -> False
                           "no"    -> False
                           "0"     -> False
                           _       -> defaultVal

-- | Parses a file containing a Kate XML syntax definition
-- into a 'Syntax' description.  Note that the resulting 'Syntax'
-- must be processed with 'resolveKeywords' (once the full syntax
-- map is assembled) before it can be used for tokenizing; the
-- functions in Skylighting.Loader do this automatically.
parseSyntaxDefinition :: FilePath -> IO (Either String Syntax)
parseSyntaxDefinition fp = do
  bs <- B.readFile fp
  case parseXml bs of
    Left e    -> return $ Left e
    Right doc -> runExceptT (documentToSyntax fp doc)

parseSyntaxDefinitionFromText ::
  FilePath -> TL.Text -> Either String Syntax
parseSyntaxDefinitionFromText fp xml =
    case parseXml (BL.toStrict (TLE.encodeUtf8 xml)) of
      Left e    -> Left e
      Right doc -> runIdentity $ runExceptT $ documentToSyntax fp doc

-- | Parse XML (fast-xml handles a BOM itself).
--
-- Many syntax definitions declare entities like @<!ENTITY tab "&#9;">@
-- and use them in attribute values, e.g. @String=" &tab;"@, expecting
-- a tab.  But per the XML spec, the character reference is expanded
-- when the entity is declared (4.5), so the replacement text is a
-- literal tab, and attribute-value normalization (3.3.3) turns literal
-- whitespace from entity replacement text into a space.  (A character
-- reference written directly in the attribute would be kept.)  KDE's
-- parser and xml-conduit don't normalize here, and the syntax files
-- depend on that.
--
-- fast-xml follows the spec, so we escape whitespace character
-- references in the internal subset: @&#9;@ becomes @&#38;#9;@, making
-- the entity's replacement text the reference @&#9;@ itself, which
-- normalization then keeps as a tab.  We locate the subset via the
-- verbatim copy fast-xml gives us, and reparse only if it changed.
parseXml :: B.ByteString -> Either String Document
parseXml bs' =
  case parse bs of
    Left e -> Left $ renderError e
    Right doc ->
      case prologDoctype (docProlog doc) >>= doctypeInternalSubset of
        Just subset
          | subset' <- escapeWhitespaceRefs subset
          , subset' /= subset
          , (before, after) <- B.breakSubstring subset bs
          , not (B.null after)
          -> either (Left . renderError) Right $
               parse (before <> subset' <> B.drop (B.length subset) after)
        _ -> Right doc
 where
  bs = B.filter (/= 13) bs' -- remove CRs

-- | Replace @&#@ with @&#38;#@ in character references to tab,
-- newline, or carriage return.
escapeWhitespaceRefs :: B.ByteString -> B.ByteString
escapeWhitespaceRefs t =
  case B.breakSubstring "&#" t of
    (before, rest)
      | B.null rest -> before
      | otherwise ->
          let (ref, rest') = B.break (== 59) (B.drop 2 rest) -- ';'
              isWs = case B8.unpack ref of
                       'x':hex -> readMay ("0x" ++ hex) `elem` wsCodes
                       dec     -> readMay dec `elem` wsCodes
           in before <> (if isWs then "&#38;#" else "&#") <> ref <>
                escapeWhitespaceRefs rest'
 where
  wsCodes = map Just [9, 10, 13 :: Int]

-- | Resolve Keyword matchers that refer to lists; following up
-- include directives in the syntax map and producing WordSets.
resolveKeywords :: SyntaxMap -> SyntaxMap
resolveKeywords sm = sm{ smSyntaxes = M.map goSyntax (smSyntaxes sm) }
 where
   goSyntax syntax = syntax{ sContexts = M.map (goContext (sLists syntax))
                                                 (sContexts syntax) }
   goContext lists context = context{ cRules = map (goRule lists)
                                                 (cRules context) }
   goRule lists rule =
     case rMatcher rule of
        Keyword kwattr (Left listname) ->
          case M.lookup listname lists of
            Nothing -> rule
            Just lst -> rule{ rMatcher =
             Keyword kwattr (Right (makeWordSet (keywordCaseSensitive kwattr)
                                      (foldr goItem [] lst))) }
        _ -> rule

   goItem (Item t) ts = t:ts
   goItem (IncludeList (syntaxname,listname)) ts =
     case M.lookup syntaxname (smSyntaxes sm) >>=
          M.lookup listname . sLists of
       Nothing -> ts
       Just lst -> foldr goItem ts lst

-- | Parses an XML 'Document' as a 'Syntax' description.
documentToSyntax :: Monad m
                 => FilePath -- ^ used for short name
                 -> Document
                 -> ExceptT String m Syntax
documentToSyntax fp Document{ docRoot = rootEl } = do
  unless (elementName rootEl == "language") $
    throwError "Root element is not language"
  let filename = takeFileName fp
  let casesensitive = vBool True $ getAttrValue "casesensitive" rootEl

  hlEl <- case getElementsNamed "highlighting" rootEl of
            []      -> throwError "No highlighting element"
            (hl:_)  -> return hl

  lists <- M.fromList <$> mapM getList (getElementsNamed "list" hlEl)

  let itemDatas = getItemData hlEl

  let defKeywordAttr = getKeywordAttrs casesensitive rootEl

  let contextEls = getElementsNamed "contexts" hlEl >>=
                   getElementsNamed "context"

  let syntaxname = getAttrValue "name" rootEl

  contexts <- mapM
    (getContext syntaxname itemDatas lists defKeywordAttr)
    contextEls

  startingContext <- case contexts of
                       (c:_) -> return $ cName c
                       []    -> throwError "No contexts"

  return Syntax{
             sName       = getAttrValue "name" rootEl
           , sFilename   = filename
           , sShortname  = T.pack $ pathToLangName filename
           , sAuthor     = getAttrValue "author" rootEl
           , sVersion    = getAttrValue "version" rootEl
           , sLicense    = getAttrValue "license" rootEl
           , sExtensions = words $ map (\c -> if c == ';' then ' ' else c)
                                 $ T.unpack
                                 $ getAttrValue "extensions" rootEl
           , sLists      = lists
           , sContexts   = M.fromList
                  [(cName c, c) | c <- contexts]
           , sStartingContext = startingContext
           }

getElementsNamed :: B.ByteString -> Element -> [Element]
getElementsNamed = childrenNamed

getAttrValue :: B.ByteString -> Element -> Text
getAttrValue key el = maybe mempty toText $ attr key el

getTextContent :: Element -> Text
getTextContent el =
  toText $ mconcat [t | n <- elementChildren el
                      , t <- case n of
                               NodeText t' -> [t']
                               NodeCData t' -> [t']
                               _ -> []]

getList :: Monad m => Element -> ExceptT String m (Text, [ListItem])
getList el = do
  case attr "name" el of
    Nothing   -> throwError "No name attribute on list"
    Just name -> (toText name,) <$> mapM toListItem (children el)
 where
   toListItem el' = case elementName el' of
                      "item"    -> return $ Item $ T.strip $ getTextContent el'
                      "include" -> do
                        let (syntaxname, listname) =
                                splitContext (getTextContent el')
                        return $ IncludeList (syntaxname, listname)
                      x -> throwError $ "Unknown element " ++ show x ++
                                        " in list"

splitContext :: Text -> (Text, Text)
splitContext t =
  case T.breakOn "##" (T.strip t) of
    (x, y) | T.null y  -> ("", x)
           | otherwise -> (T.drop 2 y, x)

getParser :: Monad m
          => Text -> ItemData -> M.Map Text [ListItem] -> KeywordAttr
          -> Text -> Element -> ExceptT String m Rule
getParser syntaxname itemdatas lists kwattr cattr el = do
  let name = toText $ elementName el
  let attribute = getAttrValue "attribute" el
  let context = getAttrValue "context" el
  let char0 = readChar $ getAttrValue "char" el
  let char1 = readChar $ getAttrValue "char1" el
  let str' = getAttrValue "String" el
  -- rules default to case-sensitive matching; the language's
  -- casesensitive attribute applies only to keyword lists (as in KDE):
  let insensitive = vBool False $ getAttrValue "insensitive" el
  let includeAttrib = vBool False $ getAttrValue "includeAttrib" el
  let weakDelim = Set.fromList $ T.unpack $ getAttrValue "weakDeliminator" el
  let additionalDelim = Set.fromList $ T.unpack $
                          getAttrValue "additionalDeliminator" el
  -- In KDE the word delimiters of a rule are the language's word
  -- delimiters (standard delimiters as modified by additionalDeliminator
  -- and weakDeliminator on general > keywords, which we get from
  -- kwattr), further modified by the additionalDeliminator and
  -- weakDeliminator attributes on the rule itself:
  let ruleDelims = Set.union (keywordDelims kwattr) additionalDelim
                     Set.\\ weakDelim
  let lookahead = vBool False $ getAttrValue "lookAhead" el
  let firstNonSpace = vBool False $ getAttrValue "firstNonSpace" el
  let column' = getAttrValue "column" el
  let dynamic = vBool False $ getAttrValue "dynamic" el
  let minimal = vBool False $ getAttrValue "minimal" el
  childRules <- mapM (getParser syntaxname itemdatas lists kwattr attribute)
                  (children el)
  let tildeRegex = name == "RegExpr" && T.take 1 str' == "^"
  let str = if tildeRegex then T.drop 1 str' else str'
  let column = if tildeRegex
                  then Just (0 :: Int)
                  else either (const Nothing) (Just . fst) $
                         TR.decimal column'
  let re = RegExpr RE{ reString = TE.encodeUtf8 str
                     , reCaseSensitive = not insensitive
                     , reMinimal = minimal }
  let contextSwitches = parseContextSwitches syntaxname context
  let (incsyntax, inccontext) =
        case contextSwitches of
          (Push (s,c) : _)  -> (s,c)
          _ -> error "IncludeRules doesn't specify a syntax and context"
  matcher <- case name of
                 "DetectChar" -> return $ DetectChar char0
                 "Detect2Chars" -> return $ Detect2Chars char0 char1
                 "AnyChar" -> return $ AnyChar $ Set.fromList $ T.unpack str
                 "RangeDetect" -> return $ RangeDetect char0 char1
                 "StringDetect" -> return $ StringDetect str
                 "WordDetect" -> return $ WordDetect str
                 "RegExpr" -> return re
                 -- an insensitive attribute on the keyword rule itself
                 -- (if present) overrides the case sensitivity of the
                 -- keyword list, and additionalDeliminator and
                 -- weakDeliminator attributes adjust its delimiters
                 -- (as in KDE):
                 "keyword" -> return $
                   let kwattr' = if isJust (attr "insensitive" el)
                                    then kwattr{ keywordCaseSensitive =
                                                   not insensitive }
                                    else kwattr
                    in Keyword kwattr'{ keywordDelims = ruleDelims }
                               (Left str)
                 "Int" -> return Int
                 "Float" -> return Float
                 "HlCOct" -> return HlCOct
                 "HlCHex" -> return HlCHex
                 "HlCStringChar" -> return HlCStringChar
                 "HlCChar" -> return HlCChar
                 -- KDE uses the first character of the char attribute,
                 -- or backslash if it is absent or empty:
                 "LineContinue" -> return $ LineContinue $
                    case T.uncons (getAttrValue "char" el) of
                      Just (c, _) -> c
                      Nothing     -> '\\'
                 "IncludeRules" -> return $
                   IncludeRules (incsyntax, inccontext)
                 "DetectSpaces" -> return DetectSpaces
                 "DetectIdentifier" -> return DetectIdentifier
                 _ -> throwError $ "Unknown element " ++ T.unpack name

  return $ Rule{ rMatcher = matcher
               , rAttribute = fromMaybe NormalTok $
                    if T.null attribute
                       then M.lookup cattr itemdatas
                       else M.lookup attribute itemdatas
               , rIncludeAttribute = includeAttrib
               , rWordDelimiters = ruleDelims
               , rDynamic = dynamic
               , rCaseSensitive = not insensitive
               , rChildren = childRules
               , rContextSwitch = if name == "IncludeRules"
                                     then []
                                     else contextSwitches
               , rLookahead = lookahead
               , rFirstNonspace = firstNonSpace
               , rColumn = column
               }


getContext :: Monad m
           => Text
           -> ItemData
           -> M.Map Text [ListItem]
           -> KeywordAttr
           -> Element
           -> ExceptT String m Context
getContext syntaxname itemDatas lists kwattr el = do
  let name = getAttrValue "name" el
  let attribute = getAttrValue "attribute" el
  let lineEmptyContext = getAttrValue "lineEmptyContext" el
  let lineEndContext = getAttrValue "lineEndContext" el
  let fallthrough = vBool False $ getAttrValue "fallthrough" el
  let fallthroughContext = getAttrValue "fallthroughContext" el
  let dynamic = vBool False $ getAttrValue "dynamic" el

  parsers <- mapM (getParser syntaxname itemDatas lists kwattr attribute)
                  (children el)

  return $ Context {
            cName = name
          , cSyntax = syntaxname
          , cRules = parsers
          , cAttribute = fromMaybe NormalTok $ M.lookup attribute itemDatas
            -- lineEmptyContext defaults to lineEndContext when it is
            -- unspecified or #stay; this avoids skipping empty lines
            -- after a line continuation character (KDE context.cpp,
            -- Context::resolveContexts, see kde bug 405903):
          , cLineEmptyContext =
               case parseContextSwitches syntaxname lineEmptyContext of
                 [] -> parseContextSwitches syntaxname lineEndContext
                 cs -> cs
          , cLineEndContext =
               parseContextSwitches syntaxname lineEndContext
          , cFallthrough = fallthrough
          , cFallthroughContext =
               parseContextSwitches syntaxname fallthroughContext
          , cDynamic = dynamic
          }

getItemData :: Element -> ItemData
getItemData el = toItemDataTable $
  [(getAttrValue "name" e, getAttrValue "defStyleNum" e)
    | e <- getElementsNamed "itemDatas" el >>= getElementsNamed "itemData"
  ]

-- The default case sensitivity of keyword lists is given by the
-- casesensitive attribute on the language element, and may be
-- overridden by the casesensitive attribute on general > keywords:
getKeywordAttrs :: Bool -> Element -> KeywordAttr
getKeywordAttrs casesensitive el =
  case getElementsNamed "general" el >>= getElementsNamed "keywords" of
     []    -> defaultKeywordAttr{ keywordCaseSensitive = casesensitive }
     (x:_) ->
       let weakDelim = T.unpack $ getAttrValue "weakDeliminator" x
           additionalDelim = T.unpack $ getAttrValue "additionalDeliminator" x
        in KeywordAttr { keywordCaseSensitive =
                             vBool casesensitive $ getAttrValue "casesensitive" x
                       , keywordDelims = Set.union standardDelims
                           (Set.fromList additionalDelim)
                             Set.\\ Set.fromList weakDelim }

parseContextSwitches :: Text -> Text -> [ContextSwitch]
parseContextSwitches syntaxname t =
  if T.null t || t == "#stay"
     then []
     else
       case T.stripPrefix "#pop" t of
          Just rest ->
            Pop : parseContextSwitches syntaxname rest
          Nothing ->
            -- a sequence of contexts separated by !; in
            -- A!B!C, C is the top of the stack.
            let cs = filter (not . T.null) $ T.split (== '!') t
                toContext x =
                  let (othersyntax, contextname) = splitContext x
                      syntaxname' = if T.null othersyntax
                                       then syntaxname
                                       else othersyntax
                   in (syntaxname', contextname)
            in map (Push . toContext) cs

type ItemData = M.Map Text TokenType

toItemDataTable :: [(Text, Text)] -> ItemData
toItemDataTable = M.fromList . map (\(s,t) -> (s, toTokenType t))

toTokenType :: Text -> TokenType
toTokenType t =
  case t of
    "dsNormal"         -> NormalTok
    "dsKeyword"        -> KeywordTok
    "dsDataType"       -> DataTypeTok
    "dsDecVal"         -> DecValTok
    "dsBaseN"          -> BaseNTok
    "dsFloat"          -> FloatTok
    "dsConstant"       -> ConstantTok
    "dsChar"           -> CharTok
    "dsSpecialChar"    -> SpecialCharTok
    "dsString"         -> StringTok
    "dsVerbatimString" -> VerbatimStringTok
    "dsSpecialString"  -> SpecialStringTok
    "dsImport"         -> ImportTok
    "dsComment"        -> CommentTok
    "dsDocumentation"  -> DocumentationTok
    "dsAnnotation"     -> AnnotationTok
    "dsCommentVar"     -> CommentVarTok
    "dsOthers"         -> OtherTok
    "dsFunction"       -> FunctionTok
    "dsVariable"       -> VariableTok
    "dsControlFlow"    -> ControlFlowTok
    "dsOperator"       -> OperatorTok
    "dsBuiltIn"        -> BuiltInTok
    "dsExtension"      -> ExtensionTok
    "dsPreprocessor"   -> PreprocessorTok
    "dsAttribute"      -> AttributeTok
    "dsRegionMarker"   -> RegionMarkerTok
    "dsInformation"    -> InformationTok
    "dsWarning"        -> WarningTok
    "dsAlert"          -> AlertTok
    "dsError"          -> ErrorTok
    _                  -> NormalTok

-- Note, some xml files have "\\" for a backslash,
-- others have "\".  Not sure what the rules are, but
-- this covers both bases:
readChar :: Text -> Char
readChar t = case T.unpack t of
                  [c] -> c
                  s   -> readDef '\xffff' $ "'" ++ s ++ "'"

pathToLangName :: String -> String
pathToLangName s = capitalize (camelize (takeBaseName s))

camelize :: String -> String
camelize (d:c:cs) | not (isAlphaNum d) = toUpper c : camelize cs
camelize (c:cs)   = c : camelize cs
camelize []       = []

capitalize :: String -> String
capitalize (c:cs) = toUpper c : cs
capitalize []     = []
