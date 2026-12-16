{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}
module Ide.Plugin.Eval.Config
  ( properties
  , getEvalConfig
  , EvalConfig(..)
  ) where

import           Data.Text             (Text)
import           Development.IDE
import           Ide.Plugin.Properties
import           Ide.Types             (PluginId)

-- | The Eval plugin configuration. (see 'properties')
data EvalConfig = EvalConfig
  { eval_cfg_diff          :: Bool
  , eval_cfg_exception     :: Bool
  , eval_cfg_run_io        :: Bool
  , eval_cfg_actions_files :: [FilePath]
  }
  deriving (Eq, Ord, Show)

properties :: Properties
    '[ 'PropertyKey "actionsFiles" ('TArray FilePath)
     , 'PropertyKey "runIo" 'TBoolean
     , 'PropertyKey "exception" 'TBoolean
     , 'PropertyKey "diff" 'TBoolean
     ]
properties = emptyProperties
  & defineBooleanProperty #diff
    "Enable the diff output (WAS/NOW) of eval lenses" True
  & defineBooleanProperty #exception
    "Enable marking exceptions with `*** Exception:` similarly to doctest and GHCi." False
  & defineBooleanProperty #runIo
    "Enable running `IO` actions" True
  & defineArrayProperty #actionsFiles
    "Path to a module whose exported functions generate eval lenses" []

getEvalConfig :: PluginId -> Action EvalConfig
getEvalConfig plId =
    EvalConfig
    <$> usePropertyAction #diff plId properties
    <*> usePropertyAction #exception plId properties
    <*> usePropertyAction #runIo plId properties
    <*> usePropertyAction #actionsFiles plId properties
