{-# LANGUAGE CPP                       #-}
{-# LANGUAGE DuplicateRecordFields     #-}
{-# LANGUAGE ExtendedDefaultRules      #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE OverloadedStrings         #-}
{-# LANGUAGE RecordWildCards           #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}
module Ide.Plugin.Eval.Run
( runCodeLens
, runCommand
, runRules
) where

import           Control.Applicative                  (Alternative ((<|>)))
import           Control.Lens                         ((&))
import           Control.Monad                        (guard)
import           Control.Monad.IO.Class               (MonadIO (liftIO))
import           Control.Monad.Trans.Except           (ExceptT (..), runExceptT)
import           Data.Aeson                           (toJSON)
import           Data.Foldable                        (toList, traverse_)
import qualified Data.Map                             as Map
import           Data.Maybe                           (mapMaybe)
import           Data.Text                            (Text)
import qualified Data.Text                            as T
import           Development.IDE.Core.Rules           (IdeState)
import           Development.IDE.GHC.Compat           hiding (typeKind,
                                                       unitState)
import           Development.IDE.GHC.Util             (evalGhcEnv)
import           Development.IDE.Types.Location       (toNormalizedFilePath')
import           GHC                                  (execOptions)


import           Development.IDE.Core.RuleTypes       (TypeCheck (..),
                                                       tmrTypechecked)

import           Development.IDE.Core.PluginUtils
#if MIN_VERSION_ghc(9,13,0)
import           GHC.Types.Avail                      (DetOrdAvails (DefinitelyDeterministicAvails),
                                                       sortAvails)
import           GHC.Types.Name.Set                   (nameSetElemsStable)
#endif
import           Development.IDE                      (GetParsedModule (GetParsedModule),
                                                       Rules, cmapWithPrio,
                                                       defineNoDiagnostics,
                                                       srcSpanToRange, use_)
import           Development.IDE.Core.PositionMapping (toCurrentRange)
import           GHC.Tc.Utils.TcType                  (isUnitTy,
                                                       tcSplitIOType_maybe)
import           GHC.Types.TypeEnv                    (lookupTypeEnv)
import           Ide.Logger                           (Priority (..), Recorder,
                                                       WithPriority, logWith)
import           Ide.Plugin.Error                     (PluginError)
import           Ide.Plugin.Eval.Code                 (execStmtCaptureResult)
import           Ide.Plugin.Eval.Config               (EvalConfig (..),
                                                       getEvalConfig)
import           Ide.Plugin.Eval.Types                hiding (unLoc)
import           Ide.Plugin.Eval.Util                 (response', timed)
import           Ide.Types
import           Language.LSP.Protocol.Message
import           Language.LSP.Protocol.Types
import           Language.LSP.Server
#if MIN_VERSION_ghc(9,11,0)
import           GHC.Unit.Module.ModIface             (IfaceTopEnv (..))
#endif

import           Control.Monad.Trans                  (lift)
import           Ide.Plugin.Eval.Handlers             (enqueueSession,
                                                       evalSetup)
runCommandName :: CommandId
runCommandName = "runCommand"

isIOUnit :: Type -> Bool
isIOUnit = maybe False (isUnitTy . snd) . tcSplitIOType_maybe

runRules :: Recorder (WithPriority Log) -> PluginId -> Rules ()
runRules = listDeclsInTypecheckedModuleRule

listDeclsInTypecheckedModuleRule ::  Recorder (WithPriority Log) -> PluginId -> Rules ()
listDeclsInTypecheckedModuleRule recorder plId = defineNoDiagnostics (cmapWithPrio LogShake recorder) $ \GetEvalRunTopLevelDecls nfp -> do
        parsed <- use_ GetParsedModule nfp
        typecheck <- use_ TypeCheck nfp
        evalCfg <- getEvalConfig plId
        let theEnv = typecheck
                & tmrTypechecked
            typeEnv = tcg_type_env theEnv
            locatedModule = pm_parsed_source parsed
            locatedDeclarations = hsmodDecls . unLoc $ locatedModule
            locatedDeclarationMap = Map.fromList $ do
                L l (SigD _ (TypeSig _ names _)) <- locatedDeclarations
                name <- names
                let theOccName = occName . unLoc $ name
                theRange <- toList . srcSpanToRange . getLoc $ l
                return (theOccName, theRange)

            getId name =
                case lookupTypeEnv typeEnv name of
                    Just (AnId theId) -> Just (name, theId)
                    _                 -> Nothing

            topLevelDecls = theEnv
                & tcg_rdr_env
                & globalRdrEnvElts
                & filter isLocalGRE
                & mapMaybe (getId . gre_name)

        pure . Just . RunTopLevelDecls $ do
                guard . eval_cfg_run_io $ evalCfg
                (name, theId) <- topLevelDecls
                guard . isIOUnit . idType $ theId
                let nameAsText = T.pack . occNameString . occName $ name
                range <- toList (
                    (Map.lookup (occName name) locatedDeclarationMap)
                    <|> (srcSpanToRange (nameSrcSpan name))
                    )
                return (range, nameAsText)

mkRunCommands :: Recorder (WithPriority Log) -> IdeState -> PluginId -> TextDocumentIdentifier -> ExceptT PluginError (HandlerM Config) [(Range, Command)]
mkRunCommands recorder st plId textDocument =
    let dbg = logWith recorder Debug
        perf = timed (\lbl duration -> dbg $ LogExecutionTime lbl duration)
     in
        perf "evalMkRunCommands" $
            do
                let TextDocumentIdentifier uri = textDocument
                fp <- uriToFilePathE uri
                let nfp = toNormalizedFilePath' fp
                (topLevelDecls, positionMapping) <- runActionE "eval.run.TopLevelDecls" st $ useWithStaleE GetEvalRunTopLevelDecls nfp
                pure $ do
                    (range, name) <- ioUnitDecls topLevelDecls
                    positionedRange <- toList . toCurrentRange positionMapping $ range
                    let
                        args = EvalRunParams textDocument name Nothing
                        cmd' = mkLspCommand plId runCommandName "Run..." (Just [toJSON args])
                    pure (positionedRange, cmd')


runCodeLens :: Recorder (WithPriority Log) -> PluginMethodHandler IdeState Method_TextDocumentCodeLens
runCodeLens recorder st plId CodeLensParams{_textDocument} = do
    rangeCommands <- mkRunCommands recorder st plId _textDocument
    pure
        $ InL
            [ CodeLens range (Just command) Nothing
            | (range, command) <- rangeCommands
            ]


showErrorPopup :: Text -> ExceptT PluginError (HandlerM Config) ()
showErrorPopup errorMessage =
    lift $ pluginSendNotification SMethod_WindowShowMessage $
                        ShowMessageParams
                            { _type_ = MessageType_Error
                            , _message = errorMessage
                            }

logOutputText :: Text -> ExceptT PluginError (HandlerM Config) ()
logOutputText output =
    lift $ pluginSendNotification SMethod_WindowLogMessage $
        LogMessageParams
            { _type_ = MessageType_Info
            , _message = output
            }

runEvalRunCmd :: Recorder (WithPriority Log) -> PluginId -> CommandFunction IdeState EvalRunParams
runEvalRunCmd recorder _plId st mtoken EvalRunParams{..} =
    let dbg = logWith recorder Debug
        perf = timed (\lbl duration -> dbg $ LogExecutionTime lbl duration)
        cmd :: ExceptT PluginError (HandlerM Config) WorkspaceEdit
        cmd = do
            let TextDocumentIdentifier{_uri} = module_
            fp <- uriToFilePathE _uri
            let nfp = toNormalizedFilePath' fp
            final_hscEnv <- enqueueSession st nfp False

            res <- liftIO $ evalGhcEnv final_hscEnv $ do
                evalSetup
                let parenthizedName = "(" <> T.unpack value <> ")"
                execStmtCaptureResult recorder parenthizedName execOptions
            case res of
                Left error   -> showErrorPopup . T.pack $ error
                Right output -> traverse_ (logOutputText . T.pack) output

            return $ WorkspaceEdit Nothing Nothing Nothing

     in perf "evalCmd" $ ExceptT $
            pluginWithIndefiniteProgress "Evaluating" mtoken Cancellable $ \_updater ->
                runExceptT $ response' cmd

runCommand :: Recorder (WithPriority Log) -> PluginId -> PluginCommand IdeState
runCommand recorder plId = PluginCommand runCommandName "evaluate" (runEvalRunCmd recorder plId)
