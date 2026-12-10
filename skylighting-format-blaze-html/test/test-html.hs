module Main where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Skylighting.Format.HTML (styleToCss)
import Skylighting.Types (Color (RGB), Style (..))

main :: IO ()
main = unless (themeRule `isInfixOf` unwords (words (styleToCss style))) $
  fail "Theme colors should apply to inline code and the outer block container"
  where
    style = Style { tokenStyles = mempty
                  , defaultColor = Just (RGB 1 2 3)
                  , backgroundColor = Just (RGB 4 5 6)
                  , lineNumberColor = Nothing
                  , lineNumberBackgroundColor = Nothing
                  }
    themeRule = "div.sourceCode, :not(pre) > code.sourceCode " ++
                "{ color: #010203; background-color: #040506; }"
