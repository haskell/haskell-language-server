{-# LANGUAGE OverloadedStrings #-}

module Development.IDE.GHC.ExactPrint.CPP
  ( isCppModule
  , spanHasCpp
  , isCppDirective
  ) where

import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Data.Text.Utf16.Rope.Mixed  (Rope)
import           Development.IDE.Core.Text   (takeLineRange)
import           Development.IDE.GHC.Compat  (DynFlags, xopt)
import qualified GHC.LanguageExtensions.Type as LangExt
import           Language.LSP.Protocol.Types (Position (..), Range (..))

isCppModule :: DynFlags -> Bool
isCppModule = xopt LangExt.Cpp

-- | Whether the source over @range@ holds a CPP directive.
spanHasCpp :: Rope -> Range -> Bool
spanHasCpp rope (Range (Position l0 _) (Position l1 _)) =
  any isCppDirective (takeLineRange (fromIntegral l0) (fromIntegral l1) rope)

-- | Whether a line is a CPP directive. In a source compiled with CPP a directive
-- is the only line whose first non-space character is @#@.
isCppDirective :: Text -> Bool
isCppDirective = T.isPrefixOf "#" . T.stripStart
