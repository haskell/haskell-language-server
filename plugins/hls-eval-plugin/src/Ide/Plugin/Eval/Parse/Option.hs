{-# OPTIONS_GHC -Wwarn #-}

-- | GHC language options parser
module Ide.Plugin.Eval.Parse.Option (
    langOptions,
    parseSetFlags,
) where

import           Control.Arrow        (left)
import           Data.Void            (Void)
import           Text.Megaparsec
import           Text.Megaparsec.Char

{- |
>>> langOptions ":set   -XBinaryLiterals  -XOverloadedStrings "
Right ["BinaryLiterals","OverloadedStrings"]

>>> langOptions ":set"
Right []

>>> langOptions ""
Left "No match"
-}
langOptions :: String -> Either String [String]
langOptions =
  left errorBundlePretty
  . parse (space *> languageOpts <* eof) ""

{- |
Extract the flags of a @:set@ or @:seti@ command.

In GHCi, @:seti@ differs from @:set@ in that its flags do not apply to modules
loaded afterwards. We do not load modules while evaluating, so we treat both
commands the same. This includes package flags, which GHCi refuses in @:seti@.

>>> parseSetFlags ":set -XLambdaCase"
Just "-XLambdaCase"

>>> parseSetFlags ":seti -XLambdaCase"
Just "-XLambdaCase"

>>> parseSetFlags ":settings -XLambdaCase"
Nothing
-}
parseSetFlags :: String -> Maybe String
parseSetFlags = parseMaybe
    (hspace *> chunk ":set" *> optional (char 'i')
        *> hspace1 *> takeRest
        :: Parsec Void String String
    )

-- >>> parseMaybe languageOpts ":set -XBinaryLiterals -XOverloadedStrings"
-- Just ["BinaryLiterals","OverloadedStrings"]
languageOpts :: Parsec Void String [String]
languageOpts = string ":set" *> space1
  *> many (string "-X" *> many letterChar <* space)
