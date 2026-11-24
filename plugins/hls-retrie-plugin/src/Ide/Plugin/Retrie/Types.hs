{-# LANGUAGE DeriveAnyClass #-}
module Ide.Plugin.Retrie.Types
  ( SiteRestriction(..)
  , RunRetrieParams(..)
  , RunRetrieInlineThisParams(..)
  , RetrieResolveData(..)
  ) where

import           Data.Aeson
import qualified Data.Text                 as T
import           Development.IDE
import           GHC.Generics
import           Retrie.Rewrites

import           Ide.Plugin.Retrie.Orphans ()

-- | Optionally restrict rewrites to a single location (i.e. inline this use
-- site only).
data SiteRestriction
  = Everywhere    -- ^ rewrite everywhere
  | Site Location -- ^ rewrite only here
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Parameters for the runRetrie rewrite.
data RunRetrieParams = RunRetrieParams
  { spec            :: RewriteSpec
  , originatingFile :: Uri
  , site            :: SiteRestriction
  }
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

data RunRetrieInlineThisParams = RunRetrieInlineThisParams
  { inlineIntoThisLocation :: SiteRestriction
  , inlineTargetFile       :: Uri
  , inlineFromThisLocation :: Location
  , inlineThisDefinition   :: T.Text
  }
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Data passed back from the client as part of the resolve stage.
data RetrieResolveData
  = ResolveRunRetrie RunRetrieParams
  | ResolveInlineThis RunRetrieInlineThisParams
  deriving (Eq, Show, Generic, FromJSON, ToJSON)
