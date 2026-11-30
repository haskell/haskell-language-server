{-# LANGUAGE CPP               #-}
{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# OPTIONS_GHC -Wno-orphans   #-}
{-# LANGUAGE LambdaCase        #-}

module Ide.Plugin.Rename (descriptor, Log) where

import           Control.Applicative                   ((<|>))
import           Control.Lens                          ((^.))
import           Control.Monad
import           Control.Monad.Except                  (ExceptT, throwError)
import           Control.Monad.IO.Class                (MonadIO, liftIO)
import           Control.Monad.Trans.Class             (lift)
import           Control.Monad.Trans.Except            (mapExceptT)
import           Data.Either                           (rights)
import           Data.Foldable                         (fold, minimumBy)
import           Data.Functor.Identity                 (Identity, runIdentity)
import           Data.Generics
import           Data.Hashable
import           Data.HashSet                          (HashSet)
import qualified Data.HashSet                          as HS
import qualified Data.List                             as List
import           Data.List.NonEmpty                    (NonEmpty ((:|)),
                                                        groupAllWith)
import qualified Data.List.NonEmpty                    as NE
import qualified Data.Map                              as M
import qualified Data.Map.Strict                       as Map
import           Data.Maybe
import           Data.Mod.Word
import           Data.Ord                              (comparing)
import qualified Data.Text                             as T
import           Development.IDE.Core.FileStore        (getVersionedTextDoc)
import           Development.IDE.Core.PluginUtils
import           Development.IDE.Core.Rules            (usePropertyAction)
import           Development.IDE.Core.RuleTypes
import           Development.IDE.Core.Service          hiding (Log)
import           Development.IDE.Core.Shake            hiding (Log)
import           Development.IDE.GHC.Compat
#if !MIN_VERSION_ghc(9,9,0)
import           Development.IDE.GHC.Compat.ExactPrint (getEntryDP, setEntryDP)
#endif
import           Development.IDE.GHC.Compat.ExactPrint (hoistTransform)
import           Development.IDE.GHC.Error
import           Development.IDE.GHC.ExactPrint        hiding (Log)
import qualified Development.IDE.GHC.ExactPrint        as E
import           Development.IDE.Plugin.CodeAction
import           Development.IDE.Spans.AtPoint
import           Development.IDE.Types.HscEnvEq        (HscEnvEq (hscEnv))
import           Development.IDE.Types.Location
import           Generics.SYB.GHC                      (everywhereM')
import           GHC.Iface.Ext.Types                   (HieAST (..),
                                                        HieASTs (..),
                                                        NodeOrigin (..),
                                                        SourcedNodeInfo (..))
import           GHC.Iface.Ext.Utils                   (generateReferencesMap)
import           HieDb                                 ((:.) (..))
import           HieDb.Query
import           HieDb.Types                           (RefRow (refIsGenerated))
import           Ide.Logger
import           Ide.Plugin.Error
import           Ide.Plugin.Properties
import qualified Ide.Plugin.Rename.Module              as ModuleRename
import qualified Ide.Plugin.Rename.ModuleName          as ModuleName
import           Ide.PluginUtils
import           Ide.Types
import qualified Language.LSP.Protocol.Lens            as L
import           Language.LSP.Protocol.Message
import           Language.LSP.Protocol.Types

instance Hashable (Mod a) where hash n = hash (unMod n)

data Log
    = LogExactPrint E.Log
    | LogModuleName ModuleName.Log
    | LogModuleRename ModuleRename.Log

instance Pretty Log where
    pretty = \ case
        LogExactPrint msg -> pretty msg
        LogModuleName msg -> pretty msg
        LogModuleRename msg -> pretty msg

descriptor :: Recorder (WithPriority Log) -> PluginId -> PluginDescriptor IdeState
descriptor recorder pluginId = mkExactprintPluginDescriptor exactPrintRecorder $
    (defaultPluginDescriptor pluginId "Provides renaming of Haskell identifiers and module names")
        { pluginHandlers = mconcat
              [ mkPluginHandler SMethod_TextDocumentRename renameProvider
              , mkPluginHandler SMethod_TextDocumentPrepareRename prepareRenameProvider
              , mkPluginHandler SMethod_TextDocumentCodeLens (ModuleName.codeLens moduleNameRecorder)
              , mkPluginHandler SMethod_WorkspaceWillRenameFiles (renameModuleProvider recorder)
              ]
        , pluginCommands = [PluginCommand ModuleName.updateModuleNameCommand "Set name of module to match with file path" (ModuleName.command moduleNameRecorder)]
        , pluginConfigDescriptor = defaultConfigDescriptor
            { configCustomConfig = mkCustomConfig properties }
        }
    where
        exactPrintRecorder = cmapWithPrio LogExactPrint recorder
        moduleNameRecorder = cmapWithPrio LogModuleName recorder

prepareRenameProvider :: PluginMethodHandler IdeState Method_TextDocumentPrepareRename
prepareRenameProvider state _pluginId (PrepareRenameParams (TextDocumentIdentifier uri) pos _progressToken) = do
    nfp <- getNormalizedFilePathE uri
    HAR{hieAst} <- handleGetHieAst state nfp
    let spansWithNamesUnderCursor =
            [ srcSpan
            | (names, srcSpan) <- getNamesSpansAtPoint' hieAst pos
            , not (null names)]
    -- When this handler says that rename is invalid, VSCode shows "The element can't be renamed"
    -- and doesn't even allow you to create full rename request.
    -- This handler deliberately approximates "things that definitely can't be renamed"
    -- to mean "there is no Name at given position" (in which case
    -- `spansWithNamesUnderCursor` would be empty).
    --
    -- In particular it allows some cases through (e.g. cross-module renames),
    -- so that the full rename handler can give more informative error about them.
    pure $ case spansWithNamesUnderCursor of
        [] -> InR Null
        srcSpan : _ -> InL $ PrepareRenameResult $ InL (realSrcSpanToRange srcSpan)

renameModuleProvider :: Recorder (WithPriority Log)-> PluginMethodHandler IdeState Method_WorkspaceWillRenameFiles
renameModuleProvider recorder state _ (RenameFilesParams renames) = do
    renameResults <- mapM renameFile renames
    pure $ InL $ List.foldl' combineTextEdits (WorkspaceEdit mempty mempty mempty) $ catMaybes renameResults
    where
        recorder' = cmapWithPrio LogModuleRename recorder

        renameFile (FileRename oldUri newUri) = do
            oldNfp <- fmap toNormalizedFilePath $ uriToFilePathE $ Uri oldUri
            newNfp <- fmap toNormalizedFilePath $ uriToFilePathE $ Uri newUri
            pm <- runActionE "Rename.GetParsedModule" state
                (useE GetParsedModule oldNfp)
            let oldModuleNameM = moduleNameString . unLoc <$> (hsmodName $ unLoc $ pm_parsed_source pm)
            newModulePathM <- guessModuleName newNfp oldNfp
            case (oldModuleNameM, newModulePathM) of
                (Just oldModulePath, Just newModulePath) -> do
                    modDeclEdit <- ModuleRename.renameModuleDeclaration recorder' state oldNfp newModulePath
                    importEdits <- ModuleRename.applyRenameToImports recorder' state (T.pack oldModulePath) newModulePath $ oldNfp
                    pure $ Just $ combineTextEdits modDeclEdit importEdits
                _ -> do
                    logWith  recorder' Info $ ModuleRename.NoModuleName newNfp
                    pure Nothing

        guessModuleName newNfp oldNfp = do
            (session, _) <- runActionE "ModuleName.ghcSession" state $ useWithStaleE GhcSession oldNfp
            let srcPaths = importPaths $ hsc_dflags (hscEnv session)
            correctNames <- mapExceptT liftIO $ ModuleName.potentialModuleNames (cmapWithPrio LogModuleName recorder) state (fromNormalizedFilePath newNfp) srcPaths
            pure $ minimumBy (comparing T.length) <$> NE.nonEmpty correctNames

renameProvider :: PluginMethodHandler IdeState Method_TextDocumentRename
renameProvider state pluginId (RenameParams _prog (TextDocumentIdentifier uri) pos newNameText) = do
    nfp <- getNormalizedFilePathE uri
    directOldNames <- getNamesAtPos state nfp pos
    directRefs <- concat <$> mapM (refsAtName state nfp) directOldNames

    {- References in HieDB are not necessarily transitive. With `NamedFieldPuns`, we can have
        indirect references through punned names. To find the transitive closure, we do a pass of
        the direct references to find the references for any punned names.
        See the `IndirectPuns` test for an example. -}
    namesAtRefs <- filter ((>1) . length . snd) <$>
        mapM (\ref -> (ref,) <$> (uncurry (getNamesAtPos state) <=< locToFilePos) ref) directRefs
    let indirectOldNames = concatMap snd namesAtRefs
        -- See Note [Renaming variables bound by puns and wildcards]
        renamingLocalVariable = all isInternalName directOldNames
        isSharedField n = renamingLocalVariable && isExternalName n && matchesDirect n
        sharedFields = [(ref, nameOccName n) | (ref, names) <- namesAtRefs, n <- names, isSharedField n]
        oldNames = filter (\n -> matchesDirect n && not (isSharedField n)) indirectOldNames ++ directOldNames
        matchesDirect n = occNameFS (nameOccName n) `elem` directFS
        directFS = map (occNameFS . nameOccName) directOldNames

    case oldNames of
        -- There were no Names at given position (e.g. rename triggered within a comment or on a keyword)
        [] -> throwError $ PluginInvalidParams "No symbol to rename at given position"
        _  -> do
            refs <- HS.fromList . concat <$> mapM (refsAtName state nfp) oldNames

            -- Validate rename
            crossModuleEnabled <- liftIO $ runAction "rename: config" state $ usePropertyAction #crossModule pluginId properties
            unless crossModuleEnabled $ failWhenImportOrExport state nfp refs oldNames
            when (any isBuiltInSyntax oldNames) $ throwError $ PluginInternalError "Invalid rename of built-in syntax"

            -- Perform rename
            let newName = mkTcOcc $ T.unpack newNameText
                -- The names at shared field locations are replaced by 'recordFieldsGraft'
                filesRefs = collectWith locToUri (refs `HS.difference` HS.fromList (map fst sharedFields))
                getFileEdit (uri, locations) = do
                    verTxtDocId <- liftIO $ runAction "rename: getVersionedTextDoc" state $ getVersionedTextDoc (TextDocumentIdentifier uri)
                    getSrcEdit state verTxtDocId $
                        Graft (\_ ps -> pure $ replaceRefs newName locations ps)
                        <> recordFieldsGraft newName sharedFields
            fileEdits <- mapM getFileEdit filesRefs
            pure $ InL $ fold fileEdits

-- | Limit renaming across modules.
failWhenImportOrExport ::
    IdeState ->
    NormalizedFilePath ->
    HashSet Location ->
    [Name] ->
    ExceptT PluginError (HandlerM config) ()
failWhenImportOrExport state nfp refLocs names = do
    pm <- runActionE "Rename.GetParsedModule" state
         (useE GetParsedModule nfp)
    let hsMod = unLoc $ pm_parsed_source pm
    case (unLoc <$> hsmodName hsMod, hsmodExports hsMod) of
        (mbModName, _) | not $ any (\n -> nameIsLocalOrFrom (replaceModName n mbModName) n) names
            -> throwError $ PluginInternalError "Renaming of an imported name is unsupported"
        (_, Just (L _ exports)) | any ((`HS.member` refLocs) . unsafeSrcSpanToLoc . getLoc) exports
            -> throwError $ PluginInternalError "Renaming of an exported name is unsupported"
        (Just _, Nothing) -> throwError $ PluginInternalError "Explicit export list required for renaming"
        _ -> pure ()

---------------------------------------------------------------------------------------------------
-- Source renaming

-- | Apply a `Graft` to the `ParsedSource` for a given `Uri` to compute a `WorkspaceEdit`.
getSrcEdit ::
    IdeState ->
    VersionedTextDocumentIdentifier ->
    Graft (ExceptStringT Identity) ParsedSource ->
    ExceptT PluginError (HandlerM config) WorkspaceEdit
getSrcEdit state verTxtDocId graft = do
    ccs <- lift pluginGetClientCapabilities
    nfp <- getNormalizedFilePathE (verTxtDocId ^. L.uri)
    annAst <- runActionE "Rename.GetAnnotatedParsedSource" state
        (useE GetAnnotatedParsedSource nfp)
    dflags <- ms_hspp_opts . msrModSummary <$> runActionE "Rename.GetModSummaryWithoutTimestamps" state
        (useE GetModSummaryWithoutTimestamps nfp)
    either (throwError . PluginInternalError . T.pack) pure $
        runIdentity $ transformM dflags ccs verTxtDocId graft annAst

-- | Replace names at every given `Location` (in a given `ParsedSource`) with a given new name.
replaceRefs ::
    OccName ->
    HashSet Location ->
    ParsedSource ->
    ParsedSource
replaceRefs newName refs = everywhere $
    -- there has to be a better way...
    mkT (replaceLoc @AnnListItem) `extT`
    -- replaceLoc @AnnList `extT` -- not needed
    -- replaceLoc @AnnParen `extT` -- not needed
    -- replaceLoc @AnnPragma `extT` -- not needed
    -- replaceLoc @AnnContext `extT` -- not needed
    -- replaceLoc @NoEpAnns `extT` -- not needed
    replaceLoc @NameAnn
    where
        replaceLoc :: forall an. LocatedAn an RdrName -> LocatedAn an RdrName
        replaceLoc (L srcSpan oldRdrName)
            | isRef (locA srcSpan) = L srcSpan $ replace oldRdrName
        replaceLoc lOldRdrName = lOldRdrName
        replace :: RdrName -> RdrName
        replace (Qual modName _) = Qual modName newName
        replace _                = Unqual newName

        -- Names without a location, like the variable of a pun, are not references
        isRef :: SrcSpan -> Bool
        isRef srcSpan = case srcSpanToLocation srcSpan of
            Just loc -> loc `HS.member` refs
            Nothing  -> False

{- Note [Renaming variables bound by puns and wildcards]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With `NamedFieldPuns` and `RecordWildCards`, a local variable and a record field share a
location: the pun `foo` in `MkFoo {foo}`, or the `..` in `MkFoo {..}`. When the field is renamed,
the variable is renamed with it (see the `IndirectPuns` test). But when the variable is renamed,
the field has to keep its name, so instead the record is rewritten to name the field explicitly:
`MkFoo {foo = bar}` and `MkFoo {foo = bar, ..}`.
-}

-- | Rewrite the records that bind or use a renamed local variable through a pun or a wildcard,
-- so that they name the field explicitly. Each location is that of a pun or a @..@, together
-- with the name of the field there.
--
-- See Note [Renaming variables bound by puns and wildcards]
recordFieldsGraft :: OccName -> [(Location, OccName)] -> Graft (ExceptStringT Identity) ParsedSource
recordFieldsGraft newName = foldMap rewriteAt
  where
    rewriteAt (loc, field) = Graft $ \dflags ps ->
        case innermostRecordAt loc ps of
            Just (RecordExpr recSpan) ->
                runGraft (graftExprWithM recSpan (rewriteExpr dflags loc field)) dflags ps
            Just (RecordPat recSpan) ->
                runGraft (graftPatWithM recSpan (rewritePat dflags loc field)) dflags ps
            Nothing -> pure ps

    rewriteExpr dflags loc field (L l e@RecordCon{rcon_flds = flds}) = do
        newField <- case parseAST @AnnListItem @(HsExpr GhcPs) dflags "rename" (fieldBindText field) of
            Right (L _ RecordCon{rcon_flds = HsRecFields{rec_flds = [f]}}) -> pure f
            _ -> fail "Rename: could not build a record field"
        pure $ (\flds' -> L l e{rcon_flds = flds'}) <$> nameFieldExplicitly loc newField flds
    rewriteExpr _ _ _ _ = pure Nothing

    rewritePat dflags loc field (L l p@ConPat{pat_args = RecCon flds}) = do
        newField <- case parseAST @AnnListItem @(Pat GhcPs) dflags "rename" (fieldBindText field) of
            Right (L _ ConPat{pat_args = RecCon HsRecFields{rec_flds = [f]}}) -> pure f
            _ -> fail "Rename: could not build a record field"
        pure $ (\flds' -> L l p{pat_args = RecCon flds'}) <$> nameFieldExplicitly loc newField flds
    rewritePat _ _ _ _ = pure Nothing

    -- A record with the single field @field = newName@, parsed to get a field binding
    fieldBindText field = "X {" <> prefixOcc field <> " = " <> prefixOcc newName <> "}"
    prefixOcc occ
        | isSymOcc occ = "(" <> occNameString occ <> ")"
        | otherwise    = occNameString occ

-- | Replace the pun at the given location with the given field binding, or if there is no pun
-- there, add the field binding before the @..@.
nameFieldExplicitly ::
    Location ->
    LHsRecField GhcPs arg ->
    HsRecFields GhcPs arg ->
    Maybe (HsRecFields GhcPs arg)
nameFieldExplicitly loc newField flds
    | any isPunHere (rec_flds flds) = Just flds{rec_flds = map replacePun (rec_flds flds)}
    | isJust (rec_dotdot flds) =
        let flds' = rec_flds flds ++ [newField]
            -- The fields before the `..`, which are the ones that get printed
            dotdot = RecFieldsDotDot (length flds')
        in Just flds{rec_flds = flds', rec_dotdot = fmap (const dotdot) <$> rec_dotdot flds}
    | otherwise = Nothing
  where
    isPunHere (L l f) = hfbPun f && locA l `spanContains` loc
    replacePun fld
        | isPunHere fld = newField
        | otherwise     = fld

-- | Like 'graftWithM' for patterns, but keeps the space before the pattern. Before GHC 9.10,
-- 'graftWithM' puts the new pattern right after the previous token, so that
-- @getFoo MkFoo {..}@ would become @getFooMkFoo {foo = bar, ..}@.
graftPatWithM ::
    SrcSpan ->
    (LPat GhcPs -> TransformT (ExceptStringT Identity) (Maybe (LPat GhcPs))) ->
    Graft (ExceptStringT Identity) ParsedSource
graftPatWithM dst trans = Graft $ \dflags -> everywhereM' (mkM (graftPat dflags))
  where
    graftPat :: DynFlags -> LPat GhcPs -> TransformT (ExceptStringT Identity) (LPat GhcPs)
    graftPat dflags pat@(L src _)
        | locA src `eqSrcSpan` dst = trans pat >>= \case
            Nothing -> pure pat
            Just pat' -> do
                pat'' <- hoistTransform (either fail pure) $
                    E.annotate dflags False dst (maybeParensAST pat')
#if MIN_VERSION_ghc(9,9,0)
                pure pat''
#else
                pure $ setEntryDP pat'' (getEntryDP pat)
#endif
    graftPat _ pat = pure pat

data RecordNode = RecordExpr SrcSpan | RecordPat SrcSpan

-- | The innermost record construction or record pattern that contains the given location.
innermostRecordAt :: Location -> ParsedSource -> Maybe RecordNode
innermostRecordAt loc ps =
    fmap fst $ List.find (\(_, s) -> all (s `isInside`) (map snd candidates)) candidates
  where
    candidates = filter ((`spanContains` loc) . snd) $
        [ (RecordExpr (locA l), locA l) | L l RecordCon{} <- listify isRecordExpr ps ]
        ++ [ (RecordPat (locA l), locA l) | L l ConPat{pat_args = RecCon{}} <- listify isRecordPat ps ]
    isRecordExpr :: LHsExpr GhcPs -> Bool
    isRecordExpr (L _ RecordCon{}) = True
    isRecordExpr _                 = False
    isRecordPat :: LPat GhcPs -> Bool
    isRecordPat (L _ ConPat{pat_args = RecCon{}}) = True
    isRecordPat _                                 = False
    isInside inner outer = fromMaybe False $
        subRange <$> srcSpanToRange inner <*> srcSpanToRange outer

-- | Whether a 'SrcSpan' contains a 'Location'.
spanContains :: SrcSpan -> Location -> Bool
spanContains srcSpan (Location uri range) = case srcSpanToLocation srcSpan of
    Just (Location uri' range') -> uri == uri' && range `subRange` range'
    Nothing                     -> False

---------------------------------------------------------------------------------------------------
-- Reference finding

-- | Note: We only find exact name occurrences (i.e. type reference "depth" is 0).
refsAtName ::
    MonadIO m =>
    IdeState ->
    NormalizedFilePath ->
    Name ->
    ExceptT PluginError m [Location]
refsAtName state nfp name = do
    ShakeExtras{withHieDb} <- liftIO $ runAction "Rename.HieDb" state getShakeExtras
    ast <- handleGetHieAst state nfp
    dbRefs <- case nameModule_maybe name of
        Nothing -> pure []
        Just mod -> liftIO $ mapMaybe rowToLoc <$> withHieDb (\hieDb ->
            -- See Note [Generated references]
            filter (\(refRow HieDb.:. _) -> not $ refIsGenerated refRow) <$>
            findReferences
                hieDb
                True
                (nameOccName name)
                (Just $ moduleName mod)
                (Just $ moduleUnit mod)
                [fromNormalizedFilePath nfp]
            )
    pure $ nameLocs name ast ++ dbRefs

nameLocs :: Name -> HieAstResult -> [Location]
nameLocs name (HAR _ _ rm _ _) =
    concatMap (map (realSrcSpanToLocation . fst))
              (M.lookup (Right name) rm)

---------------------------------------------------------------------------------------------------
-- Util

getNamesAtPos :: MonadIO m => IdeState -> NormalizedFilePath -> Position -> ExceptT PluginError m [Name]
getNamesAtPos state nfp pos = do
    HAR{hieAst} <- handleGetHieAst state nfp
    pure $ getNamesAtPoint' hieAst pos

handleGetHieAst ::
    MonadIO m =>
    IdeState ->
    NormalizedFilePath ->
    ExceptT PluginError m HieAstResult
handleGetHieAst state nfp =
    -- We explicitly do not want to allow a stale version here - we only want to rename if
    -- the module compiles, otherwise we can't guarantee that we'll rename everything,
    -- which is bad (see https://github.com/haskell/haskell-language-server/issues/3799)
    fmap removeGenerated $ runActionE "Rename.GetHieAst" state $ useE GetHieAst nfp

combineTextEdits :: WorkspaceEdit -> WorkspaceEdit -> WorkspaceEdit
combineTextEdits (WorkspaceEdit c1 dc1 ca1) (WorkspaceEdit c2 dc2 ca2) =
  WorkspaceEdit c dc ca
 where
  c = liftA2 (Map.unionWith (<>)) c1 c2 <|> c1 <|> c2
  dc = dc1 <> dc2
  -- We know this might result in information loss due to the monad instance of map,
  -- but we do not expect our use of workspacedit combination to contain two changeAnnotations
  -- for the same edit.
  ca = ca1 <> ca2


{- Note [Generated references]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC inserts `Use`s of record constructor everywhere where its record selectors are used,
which leads to record fields being renamed whenever corresponding constructor is renamed.
see https://github.com/haskell/haskell-language-server/issues/2915
To work around this, we filter out compiler-generated references.
-}
removeGenerated :: HieAstResult -> HieAstResult
removeGenerated HAR{..} =
    HAR{hieAst = sourceOnlyAsts, refMap = sourceOnlyRefMap, ..}
  where
    goAsts :: HieASTs a -> HieASTs a
    goAsts (HieASTs asts) = HieASTs (fmap goAst asts)

    goAst :: HieAST a -> HieAST a
    goAst (Node (SourcedNodeInfo sniMap) sp children) =
        let sourceOnlyNodeInfos = SourcedNodeInfo $ M.delete GeneratedInfo sniMap
        in Node sourceOnlyNodeInfos sp $ map goAst children

    sourceOnlyAsts = goAsts hieAst
    -- Also need to regenerate the RefMap, because the one in HAR
    -- is generated from HieASTs containing GeneratedInfo
    sourceOnlyRefMap = generateReferencesMap $ getAsts sourceOnlyAsts

collectWith :: (Hashable a, Ord b) => (a -> b) -> HashSet a -> [(b, HashSet a)]
collectWith f = map (\(a :| as) -> (f a, HS.fromList (a:as))) . groupAllWith f . HS.toList

-- | A variant 'getNamesAtPoint' that does not expect a 'PositionMapping'
getNamesAtPoint' :: HieASTs a -> Position -> [Name]
getNamesAtPoint' hf pos =
  concat $ pointCommand hf pos (rights . M.keys . getNodeIds)

-- | A variant of `getNamesAtPoint'` that also returns source spans.
getNamesSpansAtPoint' :: HieASTs a -> Position -> [([Name], RealSrcSpan)]
getNamesSpansAtPoint' hf pos =
  pointCommand hf pos $
    \astNode -> (rights . M.keys . getNodeIds $ astNode, nodeSpan astNode)

locToUri :: Location -> Uri
locToUri (Location uri _) = uri

unsafeSrcSpanToLoc :: SrcSpan -> Location
unsafeSrcSpanToLoc srcSpan =
    case srcSpanToLocation srcSpan of
        Nothing       -> error "Invalid conversion from UnhelpfulSpan to Location"
        Just location -> location

locToFilePos :: Monad m => Location -> ExceptT PluginError m (NormalizedFilePath, Position)
locToFilePos (Location uri (Range pos _)) = (,pos) <$> getNormalizedFilePathE uri

replaceModName :: Name -> Maybe ModuleName -> Module
replaceModName name mbModName =
    mkModule (moduleUnit $ nameModule name) (fromMaybe (mkModuleName "Main") mbModName)

---------------------------------------------------------------------------------------------------
-- Config

properties :: Properties '[ 'PropertyKey "crossModule" 'TBoolean]
properties = emptyProperties
  & defineBooleanProperty #crossModule
    "Enable experimental cross-module renaming" True
