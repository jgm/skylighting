{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Skylighting.Regex (
                Regex(..)
              , RE
              , pattern RE, reCaseSensitive, reMinimal, reString
              , compileRE
              , reCanStartWith
              , compileRegex
              , matchRegex
              , matchRegexWithGroups
              , testRegex
              , isWordChar
              ) where

import Data.Aeson
import Data.Binary (Binary(..))
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS
import Data.Data
import qualified Data.IntMap.Strict as M
import Data.Bits (setBit, testBit)
import Data.Char (chr, ord)
import Data.Word (Word64)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
#if !MIN_VERSION_base(4,13,0)
import Control.Monad.Fail (MonadFail)
#endif
import Regex.KDE

import Text.Read hiding (get)

-- | A representation of a regular expression.
data RE = RE'{
    _reString        :: BS.ByteString
  , _reCaseSensitive :: Bool
  , _reMinimal       :: Bool
  , _reCompiled      :: Either String (Regex, M.IntMap Regex)
  , _reCanStart      :: Char -> Bool
}

-- We define a smart constructor which also holds the compiled regex
-- and its capturing groups, to avoid recomputing them each time we
-- tokenize.

{-# COMPLETE RE #-}
pattern RE :: BS.ByteString -> Bool -> Bool -> RE
pattern RE {reString, reCaseSensitive, reMinimal} <-
  RE' reString reCaseSensitive reMinimal _ _ where
  RE str caseSensitive minimal =
    RE' str caseSensitive minimal compiled
        (either (const (const True)) (canStartWith . fst) compiled)
   where
    compiled = fmap (\r -> (r, extractCapturingGroups r))
                    (compileRegex caseSensitive minimal str)

-- Unfortunately this means we need to derive all the instances ourselves.

instance Show RE where
  showsPrec d (RE str caseSensitive minimal) = showParen (d > 10)
    $ showString "RE {reString = "
    . showsPrec 11 str
    . showString ", reCaseSensitive = "
    . showsPrec 11 caseSensitive
    . showString ", reMinimal = "
    . showsPrec 11 minimal
    . showString "}"

instance Read RE where
  readPrec = parens . prec 10 $ do
    Ident "RE" <- lexP
    Punc "{" <- lexP
    Ident "reString" <- lexP
    Punc "=" <- lexP
    str <- readPrec
    Punc "," <- lexP
    Ident "reCaseSensitive" <- lexP
    Punc "=" <- lexP
    caseSensitive <- readPrec
    Punc "," <- lexP
    Ident "reMinimal" <- lexP
    Punc "=" <- lexP
    minimal <- readPrec
    Punc "}" <- lexP
    pure (RE str caseSensitive minimal)

toComparisonKey :: RE -> (BS.ByteString, Bool, Bool)
toComparisonKey (RE x y z) = (x, y, z)

instance Eq RE where
  x == y = toComparisonKey x == toComparisonKey y

instance Ord RE where
  x `compare` y = toComparisonKey x `compare` toComparisonKey y

conRE :: Constr
conRE = mkConstr tyRE "RE" [] Prefix
tyRE :: DataType
tyRE   = mkDataType "Skylighting.Regex.RE" [conRE]

instance Data RE where
  gfoldl k z (RE s c m) = z RE `k` s `k` c `k` m
  gunfold k z _ = k (k (k (z RE)))
  toConstr _ = conRE
  dataTypeOf _ = tyRE

instance Binary RE where
  put (RE x y z) = put x >> put y >> put z
  get = RE <$> get <*> get <*> get

instance ToJSON RE where
  toJSON re = object [ "reString"        .= encodeToText (reString re)
                     , "reCaseSensitive" .= reCaseSensitive re
                     , "reMinimal"       .= reMinimal re ]
instance FromJSON RE where
  parseJSON = withObject "RE" $ \v ->
    RE <$> ((v .: "reString") >>= decodeFromText)
       <*> v .: "reCaseSensitive"
       <*> v .:? "reMinimal" .!= False

-- functions to marshall bytestrings to text

encodeToText :: BS.ByteString -> Text.Text
encodeToText = TE.decodeUtf8 . Base64.encode

decodeFromText :: (Monad m, MonadFail m) => Text.Text -> m BS.ByteString
decodeFromText = either fail return . Base64.decode . TE.encodeUtf8

-- | The compiled regex and its capturing groups (cached in the
-- 'RE' by the smart constructor).
compileRE :: RE -> Either String (Regex, M.IntMap Regex)
compileRE = _reCompiled

-- | False if no match of the regex can begin with the given
-- character (matches always start at the beginning of the input).
-- This is used to skip regex rules that cannot match.
reCanStartWith :: RE -> Char -> Bool
reCanStartWith = _reCanStart

canStartWith :: Regex -> Char -> Bool
canStartWith re =
  case snd (firstChars re) of
    Nothing -> const True
    Just f  ->
      let lo = mask f 0
          hi = mask f 64
       in \c -> let n = ord c
                in if n < 64 then testBit lo n
                   else if n < 128 then testBit hi (n - 64)
                   else f c
 where
  mask :: (Char -> Bool) -> Int -> Word64
  mask f base = foldr (\i m -> if f (chr (base + i)) then setBit m i else m)
                      0 [0..63]

-- Whether the regex can match the empty string, and a predicate
-- satisfied by every character a match can begin with (Nothing if
-- any character can).
firstChars :: Regex -> (Bool, Maybe (Char -> Bool))
firstChars re =
  case re of
    MatchChar f -> (False, Just f)
    MatchAnyChar -> (False, Nothing)
    MatchDynamic _ -> (True, Nothing)
    MatchCaptured _ _ -> (True, Nothing)
    Subroutine _ -> (True, Nothing)
    MatchNull -> zeroWidth
    AssertWordBoundary -> zeroWidth
    AssertBeginning -> zeroWidth
    AssertEnd -> zeroWidth
    AssertPositive _ _ -> zeroWidth
    AssertNegative _ _ -> zeroWidth
    MatchSome r -> firstChars r
    Lazy r -> firstChars r
    Possessive r -> firstChars r
    MatchCapture _ r -> firstChars r
    MatchAlt r1 r2 ->
      let (n1, f1) = firstChars r1
          (n2, f2) = firstChars r2
       in (n1 || n2, orP f1 f2)
    MatchConcat r1 r2 ->
      let (n1, f1) = firstChars r1
          (n2, f2) = firstChars r2
       in if n1 then (n2, orP f1 f2) else (False, f1)
 where
  zeroWidth = (True, Just (const False))
  orP (Just f) (Just g) = Just (\c -> f c || g c)
  orP _ _ = Nothing
