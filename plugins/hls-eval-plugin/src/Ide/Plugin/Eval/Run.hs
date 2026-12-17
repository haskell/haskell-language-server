{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE RecordWildCards       #-}
module Ide.Plugin.Eval.Run
( runnerCodeLens
, runnerCommand
, runnerRules
) where

import           Control.Applicative                  (Alternative ((<|>)))
import           Control.Arrow                        (left)
import           Control.Lens                         ((&))
import           Control.Monad                        (filterM, forM, forM_,
                                                       guard)
import           Control.Monad.Catch                  (SomeException, catch)
import           Control.Monad.IO.Class               (MonadIO (liftIO))
import           Control.Monad.Trans                  (lift)
import           Control.Monad.Trans.Except           (ExceptT (..), runExceptT)
import           Data.Aeson                           (toJSON)
import           Data.Either                          (partitionEithers)
import           Data.Foldable                        (toList, traverse_)
import qualified Data.Map                             as Map
import           Data.Maybe                           (catMaybes, isJust,
                                                       mapMaybe)
import qualified Data.Set                             as Set
import           Data.Text                            (Text)
import qualified Data.Text                            as T
import qualified Data.Text.Mixed.Rope                 as Rope
import           Development.IDE                      (Action, FileDiagnostic,
                                                       GetParsedModule (GetParsedModule),
                                                       ModSummaryResult (msrModSummary),
                                                       Rules, catchSrcErrors,
                                                       cmapWithPrio,
                                                       defineNoDiagnostics,
                                                       getFileContents,
                                                       getFileExists,
                                                       showDiagnostics,
                                                       srcSpanToRange, use_)
import           Development.IDE.Core.Compile         (getModSummaryFromImports)
import           Development.IDE.Core.PluginUtils
import           Development.IDE.Core.PositionMapping (toCurrentRange)
import           Development.IDE.Core.Rules           (IdeState)
import           Development.IDE.Core.RuleTypes       (TypeCheck (..),
                                                       tmrTypechecked)
import           Development.IDE.Core.Shake           (ShakeExtras (lspEnv),
                                                       getShakeExtras)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Compat.Util      (stringToStringBuffer)
import           Development.IDE.GHC.Util             (evalGhcEnv)
import           Development.IDE.Types.Location       (toNormalizedFilePath')
import           GHC                                  (execOptions, exprType,
                                                       noBackend)
import           GHC.Driver.Env                       (hsc_all_home_unit_ids)
import           GHC.Driver.Pipeline                  (compileOne')
import           GHC.Tc.Utils.TcType                  (isUnitTy,
                                                       tcSplitIOType_maybe)
import           GHC.Types.TypeEnv                    (lookupTypeEnv)
import           Ide.Logger                           (Priority (..), Recorder,
                                                       WithPriority, logWith)
import           Ide.Plugin.Error                     (PluginError (PluginInvalidParams))
import           Ide.Plugin.Eval.Code                 (execStmtCaptureResult)
import           Ide.Plugin.Eval.Config               (EvalConfig (..),
                                                       getEvalConfig)
import           Ide.Plugin.Eval.Handlers             (SessionMode (..),
                                                       enqueueSession,
                                                       evalSetup,
                                                       initialiseSessionForEval)
import           Ide.Plugin.Eval.Types                hiding (unLoc)
import           Ide.Plugin.Eval.Util                 (timed)
import           Ide.Types
import           Language.LSP.Protocol.Message
import           Language.LSP.Protocol.Types
import           Language.LSP.Server
import qualified Language.LSP.Server                  as LSP
import           System.Directory.Extra               (makeAbsolute)
import           System.FilePath                      (isAbsolute, (</>))

#if !MIN_VERSION_ghc(9,11,0)
import           GHC.Driver.Env                       (hsc_home_unit)
import           GHC.Unit.Finder                      (addHomeModuleToFinder)
#endif
#if MIN_VERSION_ghc(9,13,0)
import           GHC.Driver.Env                       (setModuleGraph)
import           GHC.Unit.Home.Graph                  (lookupHug)
#endif

runnerCommandName :: CommandId
runnerCommandName = "runnerCommand"

isIOUnit :: Type -> Bool
isIOUnit = maybe False (isUnitTy . snd) . tcSplitIOType_maybe

resolveRunnerFiles :: PluginId -> Action [NormalizedFilePath]
resolveRunnerFiles plId = do
    evalCfg <- getEvalConfig plId

    let configuredPaths = eval_cfg_runner_files evalCfg
    shakeExtras <- getShakeExtras
    let root = LSP.resRootPath =<< lspEnv shakeExtras

    fmap catMaybes . forM configuredPaths $ \path -> do
        absolute <- liftIO $ if isAbsolute path
            then pure path
            else maybe (makeAbsolute path) (pure . (</> path)) root
        let nfp = toNormalizedFilePath' absolute
        exists <- getFileExists nfp
        pure $ if exists then Just nfp else Nothing

data RunnerModule = RunnerModule
    { runnerModuleEnv      :: HscEnv
    , runnerModuleName     :: ModuleName
    , runnerModuleFilePath :: FilePath
    , runnerModuleNames    :: [T.Text]
    }

data RunnerModuleMode = TypeCheckOnly | GenerateBytecode


loadRunnerModule ::RunnerModuleMode -> HscEnv -> NormalizedFilePath-> Action (Either [FileDiagnostic] RunnerModule)
loadRunnerModule mode env runnerFile = do
    contents <- getFileContents runnerFile
    let fp = fromNormalizedFilePath runnerFile
        buffer = stringToStringBuffer . T.unpack . Rope.toText <$> contents
        summaryFlags = case mode of
            GenerateBytecode -> setBackend ghciBackend (hsc_dflags env)
            TypeCheckOnly    -> setBackend noBackend (hsc_dflags env)
        summaryEnv = hscSetFlags summaryFlags env
    liftIO $ do
        summary <- runExceptT (getModSummaryFromImports summaryEnv fp buffer)
        case summary of
            Left diags -> pure (Left diags)
            Right msr -> do
                let ms = msrModSummary msr
                    modName = moduleName (ms_mod ms)
                homeDeps <- homeImportKeys env ms
                let graphEnv = addToModuleGraph ms homeDeps env
                compiled <- catchSrcErrors (hsc_dflags env) "runner" $
                    compileOne' Nothing graphEnv ms 1 1 Nothing emptyHomeModInfoLinkable
                case compiled of
                    Left diags -> pure (Left diags)
                    Right hmi -> do
#if !MIN_VERSION_ghc(9,11,0)
                        _ <- addHomeModuleToFinder (hsc_FC env) (hsc_home_unit env) modName (ms_location ms)
#endif

#if MIN_VERSION_ghc(9,13,0)
                        homeEnv <- loadModulesHome [hmi] graphEnv
#else
                        let homeEnv = loadModulesHome [hmi] graphEnv
#endif
                        let names = filter isValName . concatMap availNames . mi_exports . hm_iface $ hmi
                            qualify n = T.pack (moduleNameString modName <> "." <> occNameString (occName n))

                            envWithRunnerModule = makeModuleFindable (ms_mod ms) (ms_location ms) homeEnv
                        pure $ Right RunnerModule
                            { runnerModuleEnv = envWithRunnerModule
                            , runnerModuleName = modName
                            , runnerModuleFilePath = fp
                            , runnerModuleNames = qualify <$> names
                            }


homeImportKeys :: HscEnv -> ModSummary -> IO [NodeKey]
homeImportKeys env ms = map toKey <$> filterM isHomeModule candidates
  where
    candidates =
        [ (uid, imported)
        | imported <- importedNames
        , uid <- Set.toList (hsc_all_home_unit_ids env)
        ]
    toKey (uid, imported) = NodeKey_Module (ModNodeKeyWithUid (GWIB imported NotBoot) uid)
#if MIN_VERSION_ghc(9,13,0)
    importedNames = [unLoc imported | (_, _, imported) <- ms_textual_imps ms]
    isHomeModule (uid, imported) = isJust <$> lookupHug (hsc_HUG env) uid imported
#else
    importedNames = [unLoc imported | (_, imported) <- ms_textual_imps ms]
    isHomeModule (uid, imported) = pure . isJust $ lookupHug (hsc_HUG env) uid imported
#endif

addToModuleGraph :: ModSummary -> [NodeKey] -> HscEnv -> HscEnv
#if MIN_VERSION_ghc(9,13,0)
addToModuleGraph ms deps env = setModuleGraph graph env
  where
    node = ModuleNode (mkNormalEdge <$> deps) (ModuleNodeCompile ms)
    graph = mkModuleGraph (node : mgModSummaries' (hsc_mod_graph env))
#else
addToModuleGraph ms deps env = env { hsc_mod_graph = extendMG (hsc_mod_graph env) deps ms }
#endif

makeModuleFindable :: Module -> ModLocation -> HscEnv -> HscEnv
#if MIN_VERSION_ghc(9,11,0)
makeModuleFindable mdl loc env = env { hsc_FC = fc { lookupFinderCache = lookupRunnerModule } }
  where
    fc = hsc_FC env
    installed = installedModule (toUnitId (moduleUnit mdl)) (moduleName mdl)
#if MIN_VERSION_ghc(9,13,0)
    lookupRunnerModule im
        | im == installed = pure (Just (InstalledFound loc))
        | otherwise = lookupFinderCache fc im
#else
    lookupRunnerModule key@(GWIB im _)
        | im == installed = pure (Just (InstalledFound loc im))
        | otherwise = lookupFinderCache fc key
#endif
#else
makeModuleFindable _ _ env = env
#endif

importRunnerModule :: RunnerModule -> Ghc ()
importRunnerModule RunnerModule{runnerModuleName} = do
    ctx <- getContext
    setContext $ IIDecl ((simpleImportDecl runnerModuleName) {ideclQualified = QualifiedPre}) : ctx

runningCompletelyDisabled :: EvalConfig  -> Bool
runningCompletelyDisabled (EvalConfig {..}) = not eval_cfg_run_io && null eval_cfg_runner_files

runnerRules ::  Recorder (WithPriority Log) -> PluginId -> Rules ()
runnerRules recorder plId = defineNoDiagnostics (cmapWithPrio LogShake recorder) $ \GetEvalRunTargets nfp -> do
    evalCfg <- getEvalConfig plId
    if runningCompletelyDisabled evalCfg
        then pure . Just $ []
        else do
            parsed <- use_ GetParsedModule nfp
            typecheck <- use_ TypeCheck nfp
            let tcGblEnv = typecheck
                    & tmrTypechecked
                typeEnv = tcg_type_env tcGblEnv
                signatureRanges = Map.fromList $ do
                    L l (SigD _ (TypeSig _ names _)) <- hsmodDecls . unLoc . pm_parsed_source $ parsed
                    name <- names
                    let signatureName = occName . unLoc $ name
                    signatureRange <- toList . srcSpanToRange . getLoc $ l
                    return (signatureName, signatureRange)

                lookupId name =
                    case lookupTypeEnv typeEnv name of
                        Just (AnId ident) -> Just (name, ident)
                        _                 -> Nothing

                topLevelIds = tcGblEnv
                    & tcg_rdr_env
                    & globalRdrEnvElts
                    & filter isLocalGRE
                    & mapMaybe (lookupId . gre_name)

            runnerFiles <- filter (/= nfp) <$> resolveRunnerFiles plId

            (loadFailures, runnerModules) <-
                if null runnerFiles
                    then pure $ ([], [])
                    else do
                        ghcSession <- initialiseSessionForEval SessionModeTypeOnly nfp
                        partitionEithers <$> traverse (loadRunnerModule TypeCheckOnly ghcSession) runnerFiles

            forM_ loadFailures $ logWith recorder Error . LogRunnerFileDiagnostics

            let lensRange name =
                    toList (
                        (Map.lookup (occName name) signatureRanges)
                        <|> (srcSpanToRange (nameSrcSpan name))
                        )

            let ioUnitTargets = do
                    guard . eval_cfg_run_io $ evalCfg
                    (name, ident) <- topLevelIds
                    guard . isIOUnit . idType $ ident
                    let nameAsText = T.pack . occNameString . occName $ name
                    range <- lensRange name
                    return $ RunTarget range nameAsText Nothing

            targetsWithRunners <-  fmap (concatMap catMaybes) . forM runnerModules $ \runnerModule ->
                liftIO $ evalGhcEnv (runnerModuleEnv runnerModule) $ do
                    importRunnerModule runnerModule
                    sequence $ do
                        (valueName, _) <- topLevelIds
                        runnerName <- runnerModuleNames runnerModule
                        range <- lensRange valueName
                        let valueNameAsText = (T.pack . occNameString . occName $ valueName)
                            expr = "(" <> runnerName <> ") (" <> valueNameAsText <> ")"
                        return $ (do
                                resultType <-
                                    GHC.exprType TM_Default (T.unpack expr)
                                return $ if isIOUnit resultType
                                    then Just $ RunTarget range valueNameAsText (Just $ Runner runnerName (runnerModuleFilePath runnerModule))
                                    else Nothing
                            ) `catch` \(_ :: SomeException) -> pure Nothing
            pure . Just $ (ioUnitTargets <> targetsWithRunners)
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
                (runTargets, positionMapping) <- runActionE "eval.run.GetEvalRunTargets" st $ useWithStaleE GetEvalRunTargets nfp
                pure $ do
                    RunTarget range name runner <- runTargets
                    positionedRange <- toList . toCurrentRange positionMapping $ range
                    let
                        title = maybe "Run..." (("Run: " <>) . qualifiedName) runner
                        args = EvalRunParams textDocument name runner
                        cmd = mkLspCommand plId runnerCommandName title (Just [toJSON args])
                    pure (positionedRange, cmd)


runnerCodeLens :: Recorder (WithPriority Log) -> PluginMethodHandler IdeState Method_TextDocumentCodeLens
runnerCodeLens recorder st plId CodeLensParams{_textDocument} = do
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

runEvalRunnerCmd :: Recorder (WithPriority Log) -> PluginId -> CommandFunction IdeState EvalRunParams
runEvalRunnerCmd recorder _plId st mtoken EvalRunParams{..} =
    let dbg = logWith recorder Debug
        perf = timed (\lbl duration -> dbg $ LogExecutionTime lbl duration)
        cmd = do
            let TextDocumentIdentifier{_uri} = module_
            fp <- uriToFilePathE _uri
            let nfp = toNormalizedFilePath' fp
            final_hscEnv <- enqueueSession st nfp False

            (runEnv, loadedModule)  <- case runner of
                Just (Runner _ runnerFile) -> do
                    let toPluginError = PluginInvalidParams . showDiagnostics
                    runnerModule <-
                        runActionE "eval.run.loadRunnerModule" st . ExceptT $
                            left toPluginError <$> loadRunnerModule GenerateBytecode final_hscEnv (toNormalizedFilePath runnerFile)
                    return $ (runnerModuleEnv runnerModule, Just runnerModule)
                Nothing -> return (final_hscEnv, Nothing)


            res <- liftIO $ evalGhcEnv runEnv $ do
                evalSetup
                forM_ loadedModule importRunnerModule
                let parenthesisedName = "(" <> T.unpack value <> ")"
                    expr = case runner of
                        Just (Runner qualifiedName _) ->
                            "(" <> T.unpack qualifiedName <> ") " <>  parenthesisedName
                        Nothing -> parenthesisedName
                execStmtCaptureResult recorder expr execOptions
            case res of
                Left err     -> showErrorPopup . T.pack $ err
                Right output -> traverse_ (logOutputText . T.pack) output

            return $ InR Null

     in perf "evalCmd" $ ExceptT $
            pluginWithIndefiniteProgress "Evaluating" mtoken Cancellable $ \_updater ->
                runExceptT $ cmd

runnerCommand :: Recorder (WithPriority Log) -> PluginId -> PluginCommand IdeState
runnerCommand recorder plId = PluginCommand runnerCommandName "evaluate" (runEvalRunnerCmd recorder plId)
