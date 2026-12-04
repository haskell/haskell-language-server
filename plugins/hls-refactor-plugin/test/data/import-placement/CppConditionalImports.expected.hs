{-# LANGUAGE CPP #-}
module CppConditionalImports where

import Data.Maybe (fromMaybe)
#if MIN_VERSION_base(4,0,0)
import Data.List (sort)
#else
import Data.List (sortBy)
#endif
import Data.Int

f :: Int64 -> Int64
f = id
