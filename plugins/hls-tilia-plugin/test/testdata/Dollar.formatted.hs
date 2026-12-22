module Dollar where

import Data.Bifunctor (first)
import Data.Char (toUpper)

shout :: Either String Int -> Either String Int
shout result =
  first (map toUpper . reverse . filter (/= ' ') . take 40) $
    fmap (subtract 1) result
