-- | Determines which modules a rewrite will apply to.
module Ide.Plugin.Retrie.Targets (getTargets) where

import qualified Data.HashSet              as Set
import           Development.IDE
import           Retrie
import           Retrie.Monad
import           Retrie.Options

import           Ide.Plugin.Retrie.Orphans ()
import           Ide.Plugin.Retrie.Types
import           Ide.Plugin.Retrie.Utils

-- | Lists all files affected by the rewrites.
getTargets :: SiteRestriction -> Retrie a -> Set.HashSet NormalizedFilePath -> IO [NormalizedFilePath]
getTargets (Site loc) _ _ = pure [getLocationNfp loc]
getTargets _ retrie knownFiles = map toNormalizedFilePath' <$>
  getTargetFiles retrieOptions (getGroundTerms retrie)
    where
      -- TODO cover all workspaceFolders
      target = "."

      retrieOptions :: Retrie.Options
      retrieOptions = (defaultOptions target)
        { Retrie.verbosity = Loud
        , Retrie.targetFiles = map fromNormalizedFilePath $
            Set.toList knownFiles
        }

