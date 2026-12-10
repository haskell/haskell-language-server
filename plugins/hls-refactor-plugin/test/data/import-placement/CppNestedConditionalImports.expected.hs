{-# LANGUAGE CPP #-}
module CppNestedConditionalImports where

import Data.Maybe (fromMaybe)
#if MIN_VERSION_base(4,0,0)
#if MIN_VERSION_base(4,1,0)
import Data.List (sort)
#endif
import Data.Char (toUpper)
#endif
import Data.Int

f :: Int64 -> Int64
f = id
