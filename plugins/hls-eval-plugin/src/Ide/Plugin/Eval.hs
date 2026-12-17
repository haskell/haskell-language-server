{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# OPTIONS_GHC -Wwarn #-}
{-# LANGUAGE LambdaCase            #-}

{- |
Eval Plugin entry point.
-}
module Ide.Plugin.Eval (
    descriptor,
    Eval.Log(..)
    ) where

import           Development.IDE               (IdeState)
import           Ide.Logger                    (Recorder, WithPriority)
import           Ide.Plugin.Eval.Config
import qualified Ide.Plugin.Eval.Handlers      as Handlers
import           Ide.Plugin.Eval.Rules         (rules)
import qualified Ide.Plugin.Eval.Run           as Run
import qualified Ide.Plugin.Eval.Types         as Eval
import           Ide.Types                     (ConfigDescriptor (..),
                                                PluginDescriptor (..), PluginId,
                                                defaultConfigDescriptor,
                                                defaultPluginDescriptor,
                                                mkCustomConfig, mkPluginHandler)
import           Language.LSP.Protocol.Message

-- |Plugin descriptor
descriptor :: Recorder (WithPriority Eval.Log) -> PluginId -> PluginDescriptor IdeState
descriptor recorder plId =
    (defaultPluginDescriptor plId "Provides code action and lens to evaluate expressions in doctest comments")
        { pluginHandlers = mconcat
            [ mkPluginHandler SMethod_TextDocumentCodeAction (Handlers.codeAction recorder)
            , mkPluginHandler SMethod_TextDocumentCodeLens (Handlers.codeLens recorder)
            , mkPluginHandler SMethod_TextDocumentCodeLens (Run.runnerCodeLens recorder)
            ]
        , pluginCommands =
            [ Handlers.evalCommand recorder plId
            , Run.runnerCommand recorder plId
            ]
        , pluginRules =
            rules recorder
            <> Run.runnerRules recorder plId
        , pluginConfigDescriptor = defaultConfigDescriptor
                                   { configCustomConfig = mkCustomConfig properties
                                   }
        }
