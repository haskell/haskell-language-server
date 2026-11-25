{-# LANGUAGE CPP               #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | A plugin that uses the retrie library to apply source-to-source
-- transformations across the workspace.
module Ide.Plugin.Retrie
  ( descriptor
  , Log
  ) where

import           Control.Concurrent.STM           (readTVarIO)
import           Control.Exception.Safe           (throwIO, try)
import           Control.Lens.Operators
import           Control.Monad                    (forM, when)
import           Control.Monad.Error.Class        (MonadError (throwError))
import           Control.Monad.IO.Class           (MonadIO (liftIO))
import           Control.Monad.IO.Unlift          (askRunInIO)
import           Control.Monad.Trans.Class        (MonadTrans (lift))
import           Control.Monad.Trans.Except       (ExceptT (..), runExceptT)
import           Data.Bifunctor                   (second)
import           Data.Data
import           Data.Either                      (partitionEithers)
import           Data.Foldable                    (for_, toList)
import           Data.Generics                    (GenericQ, everything, extQ,
                                                   mkQ)
import           Data.Hashable                    (unhashed)
import qualified Data.IntSet                      as IntSet
import           Data.List.Extra                  (sortOn)
import qualified Data.Map                         as Map
import qualified Data.Text                        as T
import qualified Data.Text.Encoding               as T
import           Development.IDE                  hiding (pluginHandlers,
                                                   pluginRules)
import           Development.IDE.Core.PluginUtils
import           Development.IDE.Core.Rules       (getSourceFileSource)
import           Development.IDE.Core.Shake       (ShakeExtras (..),
                                                   toKnownFiles)
import qualified GHC.LanguageExtensions.Type      as LangExt
import           GHC.Parser.Annotation            (LocatedN)
import           Ide.Plugin.Error                 (PluginError (..),
                                                   getNormalizedFilePathE)
import           Ide.Plugin.Resolve               (mkCodeActionWithResolveAndCommand)
import           Ide.PluginUtils
import           Ide.Types
import qualified Language.LSP.Protocol.Lens       as L
import           Language.LSP.Protocol.Message    as LSP
import           Language.LSP.Protocol.Types      as LSP
import           Language.LSP.Server              (ProgressCancellable (Cancellable))
import           Retrie                           (Annotated (astA),
                                                   AnnotatedModule,
                                                   applyWithUpdate,
                                                   applyWithUpdateAndStrategy,
                                                   topDown)
import           Retrie.Context
import           Retrie.CPP                       (CPP (..), addImportsCPP,
                                                   printCPP)
import           Retrie.ExactPrint                (AnnotatedImports, TransformT,
                                                   transformA)
import           Retrie.Expr                      (mkLocatedHsVar)
import           Retrie.Fixity                    (FixityEnv)
import           Retrie.Monad                     (Retrie, runRetrie)
import           Retrie.Replace                   (Change (..),
                                                   Replacement (..))
import           Retrie.Rewrites
import           Retrie.Rewrites.Function         (matchToRewrites)
import           Retrie.Substitution              (HoleVal (HoleExpr),
                                                   foldSubst)
import           Retrie.Types
import           Retrie.Universe                  (Universe)
import           System.FilePath                  (takeFileName)

import           Ide.Plugin.Retrie.CodeActions
import           Ide.Plugin.Retrie.Imports
import           Ide.Plugin.Retrie.Log
import           Ide.Plugin.Retrie.Orphans        ()
import           Ide.Plugin.Retrie.Rules
import           Ide.Plugin.Retrie.Targets
import           Ide.Plugin.Retrie.Types
import           Ide.Plugin.Retrie.Utils

#if MIN_VERSION_ghc(9,9,0)
import           Development.IDE.GHC.Compat       hiding (assert, try)
#else
import           Development.IDE.GHC.Compat       hiding (try)
#endif

descriptor :: Recorder (WithPriority Log) -> PluginId -> PluginDescriptor IdeState
descriptor recorder plId =
  (defaultPluginDescriptor plId "Provides code actions to inline Haskell definitions")
    { pluginHandlers = handlers
    , pluginCommands = commands
    , pluginRules = getFixedParsedModuleRule recorder
    }
  where
    (commands, handlers) =
      mkCodeActionWithResolveAndCommand
        (cmapWithPrio LogResolve recorder)
        plId
        codeActionProvider
        (resolveProvider recorder)

-- | We receive a resolve request when the user has selected a code action in
-- the UI. The client passes back the 'RetrieResolveData' we attached to the
-- code action so we can figure out what transformation to apply.
resolveProvider :: Recorder (WithPriority Log) -> ResolveFunction IdeState RetrieResolveData Method_CodeActionResolve
resolveProvider recorder state _plId ca _uri = \case
  ResolveRunRetrie params  -> resolveRunRetrie recorder state ca params
  ResolveInlineThis params -> resolveInlineThis recorder state ca params

-- | The "Run Retrie" actions directly delegate rewrite specs to retrie.
resolveRunRetrie
  :: Recorder (WithPriority Log)
  -> IdeState
  -> CodeAction
  -> RunRetrieParams
  -> ExceptT PluginError (HandlerM Config) CodeAction
resolveRunRetrie recorder state ca RunRetrieParams{originatingFile = uri, ..} = ExceptT $
  pluginWithIndefiniteProgress (ca ^. L.title) Nothing Cancellable $ \ progress -> runExceptT $ do
    rio <- lift askRunInIO
    nfp <- getNormalizedFilePathE uri
    (errors, edits) <- liftIO $
      callRetrie
        recorder
        (rio . progress)
        state
        spec
        nfp
        site
    for_ errors $ \ err -> do
      logWith recorder Info $ LogResolve $ show err
      lift $ pluginSendNotification SMethod_WindowShowMessage $
        ShowMessageParams MessageType_Warning $ T.pack $ show err
    pure $ ca & L.edit ?~ edits

-- | The code action resolve handler for the "Inline" action. This differs from
-- the other code actions as it doesn't map directly to a retrie command.
-- The closest rewrite retrie offers in an "Unfold" which is only specified on
-- top-level bindings. The inline action allows us to target where and let
-- bindings and specific usage sites (as opposed to all uses).
resolveInlineThis
  :: Recorder (WithPriority Log)
  -> IdeState
  -> CodeAction
  -> RunRetrieInlineThisParams
  -> ExceptT PluginError (HandlerM Config) CodeAction
resolveInlineThis recorder state ca RunRetrieInlineThisParams{..} = ExceptT $
  pluginWithIndefiniteProgress (ca ^. L.title) Nothing Cancellable $ \ progress -> runExceptT $ do
    rio     <- lift askRunInIO
    defPath <- getNormalizedFilePathE $ inlineFromThisLocation ^. L.uri
    check   <- runActionE "retrie" state $ useE TypeCheck defPath
    defFix  <- fixityEnvFor <$> runActionE "retrie" state (useE GetFixity defPath)
    defPm   <- runActionE "retrie" state $ useE GetFixedParsedModule defPath
    let defSpan = getLocationSpan inlineFromThisLocation

    -- find the definition, check it and build the retrie rewrites
    b@(name, matches) <- maybe (throwError PluginStaleResolve) pure $
      findBinder (definedAt defSpan) (tmrRenamed check)
    checkBinder inlineIntoThisLocation b

    rewrites <- buildInlineRewrites defPm defSpan inlineIntoThisLocation name

    -- rewrite a single module
    target <- getNormalizedFilePathE inlineTargetFile
    let buildImports tct = renderImports <$> extractInlineImports check tct matches
    result <- liftIO $
      rewriteModule
        recorder
        (rio . progress)
        state
        defFix
        buildImports
        rewrites
        target

    -- convert the changes into a WorkspaceEdit
    edits <- case result of
      Left err -> do
        lift $ pluginSendNotification SMethod_WindowShowMessage $
          ShowMessageParams MessageType_Warning $ T.pack $ show err
        throwError $ PluginInvalidUserState $ T.pack $ show err
      Right edits ->
        pure $ WorkspaceEdit (Just $ asEditMap edits) Nothing Nothing

    pure $ ca & L.edit ?~ edits

-- | Refuse definitions we cannot inline.
checkBinder
  :: Monad m
  => SiteRestriction
  -> (LIdP GhcRn, MatchGroup GhcRn (LHsExpr GhcRn))
  -> ExceptT PluginError m ()
checkBinder siteRestriction (name, matches) = do
  when (siteRestriction == Everywhere && referencesName (unLoc name) matches) $
    throwError $ PluginInternalError $ "definition is recursive"
  -- TODO(simon): Generate a case dispatch if we can't statically determine
  -- the clause.
  when (not $ triviallySelectable matches) $
    throwError $ PluginInternalError $
      "definition has several clauses, guards or a record wildcard"

-- | Build rewrites to inline a definition, optionally restricted to a single
-- site.
buildInlineRewrites
  :: MonadIO m
  => AnnotatedModule
  -> RealSrcSpan
  -> SiteRestriction
  -> LIdP GhcRn
  -> m (Retrie ())
buildInlineRewrites defParsed defSpan siteRestriction name = do
  inlineRewrite <- liftIO $
    constructInlineFromIdentifer mempty defParsed defSpan
  let
    siteSp = siteToSpan siteRestriction
    rewrites = maybe inlineRewrite (\s -> map (headAt s) inlineRewrite) siteSp
    inline
      | isExternalName (unLoc name) =
          applyAt siteSp updateContext rewrites
      | otherwise = applyLocal siteSp defSpan rewrites
  pure inline

-- | Whether a definition's body uses the name it defines.
referencesName :: Name -> MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
referencesName name = everything (||) (False `mkQ` uses)
  where
    uses :: GRHSs GhcRn (LHsExpr GhcRn) -> Bool
    uses = everything (||) (False `mkQ` (== name))

-- | Only install rewrites when the target subtree has been reached.
applyLocal :: Maybe RealSrcSpan -> RealSrcSpan -> [Rewrite Universe] -> Retrie ()
applyLocal site defSpan rewrites = applyAt site updater moduleRewrites
  where
    -- retrie will exit early if there are no rewrites, so just stub them out
    -- at the top level.
    moduleRewrites = map (setRewriteTransformer $ \_ _ -> pure NoMatch) rewrites

    updater :: ContextUpdater
    updater c i x = do
        c' <- updateContext c i x
        pure $ if bindsDefinition i x then install c' else c'

    -- attach the rewrites at this subtree
    install c = c
      { ctxtRewriter =
          foldMap (mkLocalRewriter (ctxtInScope c)) rewrites <> ctxtRewriter c }

    -- does this node bind the target definition for it's ith child?
    bindsDefinition :: Int -> GenericQ Bool
    bindsDefinition i = ownBinds `extQ` stmts `extQ` guards
      where
        stmts :: [ExprLStmt GhcPs] -> Bool
        stmts (L _ s : _) = ownBinds s
        stmts []          = False

        guards :: GRHS GhcPs (LHsExpr GhcPs) -> Bool
        guards (GRHS _ gs _) = i == body && any (ownBinds . unLoc) gs
          where body = 2 -- after the extension field and the guard list

    ownBinds :: GenericQ Bool
    ownBinds = or . gmapQ (False `mkQ` definesIt)

    definesIt :: HsLocalBinds GhcPs -> Bool
    definesIt (HsValBinds _ (ValBinds _ binds _)) =
        or [ sp == defSpan
           | L _ FunBind{fun_id} <- toList binds
           , RealSrcSpan sp _ <- [getLocA fun_id] ]
    definesIt _ = False

applyAt :: Maybe RealSrcSpan -> ContextUpdater -> [Rewrite Universe] -> Retrie ()
applyAt (Just site) update = applyWithUpdate (atSite site update)
applyAt Nothing update     = applyWithUpdateAndStrategy update topDown

-- | In the case of nested matches, such as @f (f x)@, the cursor on the inner
-- @f@ matches both the inner and outer applications. If a match occurs within
-- an argument hole then map it to 'NoMatch' so the traversal decends into the
-- inner match.
headAt :: RealSrcSpan -> Rewrite Universe -> Rewrite Universe
headAt site q = q { qResult = second (\transform c -> fmap refuse . transform c) (qResult q) }
  where
    refuse (MatchResult sub _)
      | foldSubst (\(_, v) found -> found || holds v) False sub = NoMatch
    refuse m = m

    holds (HoleExpr e) = RealSrcSpan site Nothing `isSubspanOf` getLocA (astA e)
    holds _            = False

-- | Drop rewriters outside of the target span.
atSite :: RealSrcSpan -> ContextUpdater -> ContextUpdater
atSite site update c i x = narrow <$> update c i x
  where
    narrow c'
      | gmapQi i holdsSite x = c'
      | otherwise = c' { ctxtRewriter = mempty }

    -- anything but an expression can still lead to the site
    holdsSite :: GenericQ Bool
    holdsSite = True `mkQ` inExpr

    inExpr :: LHsExpr GhcPs -> Bool
    inExpr e = RealSrcSpan site Nothing `isSubspanOf` getLocA e

-------------------------------------------------------------------------------
-- Retrie driving code

data CallRetrieError
  = CallRetrieInternalError String NormalizedFilePath
  | NoParse NormalizedFilePath
  | NoTypeCheck NormalizedFilePath
  | CannotImport NormalizedFilePath String
  deriving (Eq)

instance Show CallRetrieError where
  show (CallRetrieInternalError msg f) = "Error rewriting " <> fileNameFromNFP f <> ": " <> msg
  show (NoParse f) = "Cannot parse " <> fileNameFromNFP f
  show (NoTypeCheck f) = "File does not typecheck " <> fileNameFromNFP f
  show (CannotImport f m) = "Cannot add import to " <> fileNameFromNFP f <> ": " <> m

instance Exception CallRetrieError

fileNameFromNFP :: NormalizedFilePath -> String
fileNameFromNFP = takeFileName . fromNormalizedFilePath

siteToSpan :: SiteRestriction -> Maybe RealSrcSpan
siteToSpan site = case site of
  Everywhere -> Nothing
  Site loc   -> Just $ getLocationSpan loc

callRetrie
  :: Recorder (WithPriority Log)
  -> (T.Text -> IO ())
  -> IdeState
  -> RewriteSpec
  -> NormalizedFilePath
  -> SiteRestriction
  -> IO ([CallRetrieError], WorkspaceEdit)
callRetrie recorder progress state spec origin site = do
  check  <- useOrFail state "retrie.check" NoTypeCheck TypeCheck origin
  defFix <- fixityEnvFor <$> useOrFail state "Retrie.GetFixity" NoTypeCheck GetFixity origin
  defPm  <- useOrFail state "Retrie.GetFixedParsedModule" NoParse GetFixedParsedModule origin

  rewrites <- parseSpecs state origin defPm defFix [spec]

  -- restrict rewrites to a specific location
  let retrie = applyAt (siteToSpan site) updateContext rewrites
  let buildImports tct = extractImports check tct spec

  knownFiles <- toKnownFiles . unhashed <$>
    liftIO (readTVarIO (knownTargetsVar $ shakeExtras state))
  targets <- getTargets site retrie knownFiles

  results <- forM targets $
    rewriteModule recorder progress state defFix buildImports retrie

  let (errors :: [CallRetrieError], replacements) = partitionEithers results
      editParams :: WorkspaceEdit
      editParams =
        WorkspaceEdit (Just $ asEditMap $ concat replacements) Nothing Nothing

  pure (errors, editParams)

isCPP :: T.Text -> Bool
isCPP = T.isPrefixOf "#"

-- | Runs the rewrites over a single target module.
rewriteModule
  :: Recorder (WithPriority Log)
  -> (T.Text -> IO ())
  -> IdeState
  -> FixityEnv
  -> (TcModuleResult -> Either String AnnotatedImports)
  -> Retrie ()
  -> NormalizedFilePath
  -> IO (Either CallRetrieError [(Uri, TextEdit)])
rewriteModule _ progress state defFix buildImports retrie nt = runExceptT $ do
  lift $ progress $ T.pack $ fileNameFromNFP nt

  targetCheck <- ExceptT $ try $
    useOrFail state "Retrie.check" NoTypeCheck TypeCheck nt
  targetFix <- ExceptT $ try $
    fixityEnvFor <$> useOrFail state "Retrie.GetFixity" NoTypeCheck GetFixity nt
  ast <- ExceptT $ try $ NoCPP <$>
    useOrFail state "Retrie.GetFixedParsedModule" NoParse GetFixedParsedModule nt
  lines <- lift $ cppLines state (tmrModSummary targetCheck) nt

  imps <- either (throwError . CannotImport nt) pure $ buildImports targetCheck

  (_, ast', change) <- lift $
    runRetrie (defFix <> targetFix) retrie ast

  when (changeHitsCPP lines change) $ throwError $
    CallRetrieInternalError "the left-hand-side of a rewrite must not span a CPP directive" nt

  let uri = filePathToUri $ fromNormalizedFilePath nt
  pure $ asTextEdits uri ast ast' $ case change of
    NoChange               -> NoChange
    Change replacements im -> Change replacements (im++[imps])

-- does anything in this Change hit one of the given lines
changeHitsCPP :: IntSet.IntSet -> Change -> Bool
changeHitsCPP _ NoChange = False
changeHitsCPP lines (Change replacements _) =
  any (replHitsCPP lines) replacements

-- does this replacement hit one of the given lines
replHitsCPP :: IntSet.IntSet -> Replacement -> Bool
replHitsCPP lines Replacement{replLocation}
  | RealSrcSpan sp _ <- replLocation
  , rs <- srcSpanStartLine sp
  , re <- srcSpanEndLine sp
  = not $ IntSet.fromList [rs..re] `IntSet.disjoint` lines
replHitsCPP _ _ = error "replacement isn't a RealSrcSpan"

-- | Request a rule result and map failure to a custom exception type.
useOrFail
  :: IdeRule r v
  => IdeState
  -> String
  -> (NormalizedFilePath -> CallRetrieError)
  -> r
  -> NormalizedFilePath
  -> IO (RuleResult r)
useOrFail state lbl mkException rule f =
  runAction lbl state (use rule f) >>= maybe (liftIO $ throwIO $ mkException f) pure

-- | Parse 'RewriteSpec' into 'Rewrite's. Throws a 'CallRetrieError' on failure.
parseSpecs
  :: IdeState
  -> NormalizedFilePath
  -> AnnotatedModule
  -> FixityEnv
  -> [RewriteSpec]
  -> IO [Rewrite Universe]
parseSpecs state origin originParsedModule originFixities specs = do
  -- retrie needs the libdir for `parseRewriteSpecs`
  libdir <- topDir . ms_hspp_opts . msrModSummary <$>
    useOrFail state "Retrie.GetModSummary" (CallRetrieInternalError "file not found") GetModSummary origin
  parseRewriteSpecs
    libdir
    (\_f -> pure $ NoCPP originParsedModule)
    originFixities
    specs

constructFromFunMatches
  :: Annotated [LocatedA (ImportDecl GhcPs)]
  -> LocatedN RdrName
  -> MatchGroup GhcPs (LocatedA (HsExpr GhcPs))
  -> TransformT IO [Rewrite Universe]
constructFromFunMatches imps fun_id fun_matches = do
  fe <- mkLocatedHsVar fun_id
  rewrites <- concat <$>
    forM (unLoc $ mg_alts fun_matches) (matchToRewrites fe imps LeftToRight)
  pure $ toURewrite <$> rewrites

constructInlineFromIdentifer
  :: Data a
  => AnnotatedImports
  -> Annotated (GenLocated l a)
  -> RealSrcSpan
  -> IO [Rewrite Universe]
constructInlineFromIdentifer imports originParsedModule originSpan =
  fmap astA $ transformA originParsedModule $ \(L _ m) ->
    case findBinder (definedAt originSpan) m of
      Just (fun_id, fun_matches) ->
        constructFromFunMatches imports fun_id fun_matches
      Nothing -> pure $ error "could not find source code to inline"

-- | Group 'TextEdit's by file.
asEditMap :: [(Uri, TextEdit)] -> Map.Map Uri [TextEdit]
asEditMap =
  Map.map (sortOn (^. L.range . L.start))
    . Map.fromListWith (++)
    . map (second pure)

asTextEdits
  :: Uri
  -> CPP AnnotatedModule
  -> CPP AnnotatedModule
  -> Change
  -> [(Uri, TextEdit)]
asTextEdits _ _ _ NoChange = []
asTextEdits _ _ _ (Change [] _) = []
asTextEdits target before after (Change _ imports) =
  map (target,) (rewriteTextEdits before (addImportsCPP imports after))

-- | Diff the module and turn them into 'TextEdit's.
rewriteTextEdits
  :: CPP AnnotatedModule
  -> CPP AnnotatedModule
  -> [TextEdit]
rewriteTextEdits before after =
  -- exact print the module before and after the ast edits
  makeDiffTextEdit
    (T.pack $ printCPP [] before)
    (T.pack $ printCPP [] after)

-- | The set of source lines that contain CPP directives.
cppLines :: IdeState -> ModSummary -> NormalizedFilePath -> IO (IntSet.IntSet)
cppLines state ms nt
  | xopt LangExt.Cpp (ms_hspp_opts ms) = do
    source <- T.decodeUtf8 <$>
      runAction "Retrie.getSourceFileSource" state (getSourceFileSource nt)
    -- determine which line numbers contain CPP directives
    let
      lines = zip [1..] (T.lines source)
      cppLines = fst <$> filter (isCPP . snd) lines
    pure $ IntSet.fromList cppLines
  | otherwise = pure IntSet.empty
