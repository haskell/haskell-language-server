{-# LANGUAGE CPP               #-}
{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# OPTIONS_GHC -Wno-orphans   #-}
{-# LANGUAGE LambdaCase        #-}

module Ide.Plugin.Rename (descriptor, Log) where

import           Control.Applicative                       ((<|>))
import           Control.Lens                              ((^.))
import           Control.Monad
import           Control.Monad.Except                      (ExceptT, throwError)
import           Control.Monad.IO.Class                    (MonadIO, liftIO)
import           Control.Monad.Trans.Class                 (lift)
import           Control.Monad.Trans.Except                (mapExceptT)
import           Data.Either                               (rights)
import           Data.Foldable                             (fold, minimumBy)
import           Data.Generics
import           Data.Hashable
import           Data.HashSet                              (HashSet)
import qualified Data.HashSet                              as HS
import qualified Data.List                                 as List
import           Data.List.NonEmpty                        (NonEmpty ((:|)),
                                                            groupAllWith)
import qualified Data.List.NonEmpty                        as NE
import qualified Data.Map                                  as M
import qualified Data.Map.Strict                           as Map
import           Data.Maybe
import           Data.Mod.Word
import           Data.Ord                                  (comparing)
import qualified Data.Text                                 as T
import           Development.IDE.Core.FileStore            (getVersionedTextDoc)
import           Development.IDE.Core.PluginUtils
import           Development.IDE.Core.Rules                (usePropertyAction)
import           Development.IDE.Core.RuleTypes
import           Development.IDE.Core.Service              hiding (Log)
import           Development.IDE.Core.Shake                hiding (Log)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Compat.ExactPrint     hiding
                                                           (noAnnSrcSpanDP,
                                                            noAnnSrcSpanDP0,
                                                            noAnnSrcSpanDP1)
import           Development.IDE.GHC.Error
import           Development.IDE.GHC.ExactPrint            hiding (Log)
import qualified Development.IDE.GHC.ExactPrint            as E
import           Development.IDE.GHC.ExactPrint.Annotation (epl, noAnnSrcSpanDP,
                                                            noAnnSrcSpanDP0,
                                                            noAnnSrcSpanDP1,
                                                            parenthesizeName)
#if !MIN_VERSION_ghc(9,9,0)
import           Development.IDE.GHC.ExactPrint.Annotation (anchorDP)
#endif
import           Development.IDE.Plugin.CodeAction
import           Development.IDE.Spans.AtPoint
import           Development.IDE.Types.HscEnvEq            (HscEnvEq (hscEnv))
import           Development.IDE.Types.Location
import           GHC                                       (DeltaPos (..),
                                                            EpAnn (..),
                                                            LocatedN,
                                                            SrcSpanAnnA,
                                                            emptyComments,
                                                            noAnn)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                                       (EpToken (..))
#else
import           GHC                                       (AddEpAnn (..))
#endif
#if MIN_VERSION_ghc(9,9,0)
import           GHC                                       (EpaLocation)
#else
import           GHC                                       (SrcSpanAnn' (..),
                                                            spanAsAnchor)
#endif
import           GHC.Iface.Ext.Types                       (ContextInfo (RecField),
                                                            HieAST (..),
                                                            HieASTs (..),
                                                            IdentifierDetails (..),
                                                            NodeOrigin (..),
                                                            SourcedNodeInfo (..))
import           GHC.Iface.Ext.Utils                       (generateReferencesMap)
import           GHC.Utils.Misc                            ((<&&>))
import           HieDb                                     ((:.) (..))
import           HieDb.Query
import           HieDb.Types                               (RefRow (refIsGenerated))
import           Ide.Logger
import           Ide.Plugin.Error
import           Ide.Plugin.Properties
import qualified Ide.Plugin.Rename.Module                  as ModuleRename
import qualified Ide.Plugin.Rename.ModuleName              as ModuleName
import           Ide.PluginUtils
import           Ide.Types
import qualified Language.LSP.Protocol.Lens                as L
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
    namesAtRefs <- filter ((>1) . length . fst . snd) <$>
        mapM (\ref -> (ref,) <$> (uncurry (getNamesAndFieldsAtPos state) <=< locToFilePos) ref) directRefs
    let indirectOldNames = concatMap (fst . snd) namesAtRefs
        -- See Note [Renaming variables bound by puns and wildcards]
        renamingLocalVariable = all isInternalName directOldNames
        sharedFieldsAtRefs =
            [ (ref, n)
            | renamingLocalVariable
            , (ref, (_, fields)) <- namesAtRefs
            , n <- fields
            , matchesDirect n
            ]
        sharedFields = map (fmap nameOccName) sharedFieldsAtRefs
        isSharedField n = n `elem` map snd sharedFieldsAtRefs
        oldNames = filter (matchesDirect <&&> not . isSharedField) indirectOldNames ++ directOldNames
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
                -- The fields at shared locations keep their names, see 'nameFieldsExplicitly'
                filesRefs = collectWith locToUri (refs `HS.difference` HS.fromList (map fst sharedFields))
                getFileEdit (uri, locations) = do
                    verTxtDocId <- liftIO $ runAction "rename: getVersionedTextDoc" state $ getVersionedTextDoc (TextDocumentIdentifier uri)
                    getSrcEdit state verTxtDocId $
                        nameFieldsExplicitly newName sharedFields . replaceRefs newName locations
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

-- | Apply a function to a `ParsedSource` for a given `Uri` to compute a `WorkspaceEdit`.
getSrcEdit ::
    IdeState ->
    VersionedTextDocumentIdentifier ->
    (ParsedSource -> ParsedSource) ->
    ExceptT PluginError (HandlerM config) WorkspaceEdit
getSrcEdit state verTxtDocId updatePs = do
    ccs <- lift pluginGetClientCapabilities
    nfp <- getNormalizedFilePathE (verTxtDocId ^. L.uri)
    annAst <- runActionE "Rename.GetAnnotatedParsedSource" state
        (useE GetAnnotatedParsedSource nfp)
    let ps = annAst
        src = T.pack $ exactPrint ps
        res = T.pack $ exactPrint (updatePs ps)
    pure $ diffText ccs (verTxtDocId, src) res IncludeDeletions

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

        isRef :: SrcSpan -> Bool
        isRef = (`HS.member` refs) . unsafeSrcSpanToLoc

{- Note [Renaming variables bound by puns and wildcards]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With `NamedFieldPuns` and `RecordWildCards`, a local variable and a record field share a
location: the pun `foo` in `MkFoo {foo}`, or the `..` in `MkFoo {..}`. When the field is renamed,
the variable is renamed with it (see the `IndirectPuns` test). But when the variable is renamed,
the field has to keep its name, so instead the record is rewritten to name the field explicitly:
`MkFoo {foo = bar}` and `MkFoo {foo = bar, ..}`.

The record is changed in place, so that exactprint prints the rest of it as it was, with its
layout and comments. A pun becomes a field binding. For a wildcard, a new field binding is put
where the `..` was, and the `..` goes one space after it. Moving the `..` needs some care,
because exactprint prints a token that has a source span at the same distance from the
previous token as in the source:

* From GHC 9.10, all tokens keep their source spans, so the tokens after the `..` would no
  longer fit. So the record is first made relative with `makeDeltaAst`, except for the start
  of the record itself.

* Before GHC 9.10, the parsed source is relative already, except for the `..`. The new field
  binding takes the span of the `..`, and exactprint counts the new name and the comma from
  the start of that span, so the `..` gets a span one space after them.
-}

-- | Rewrite the records that bind or use a renamed local variable through a pun or a wildcard,
-- so that they name the field explicitly. Each location is that of a pun or a @..@, together
-- with the name of the field there.
--
-- See Note [Renaming variables bound by puns and wildcards]
nameFieldsExplicitly :: OccName -> [(Location, OccName)] -> ParsedSource -> ParsedSource
nameFieldsExplicitly _ [] = id
nameFieldsExplicitly newName sharedFields = everywhere $
    mkT exprPun
    `extT` patPun
#if !MIN_VERSION_ghc(9,11,0)
    `extT` updatePun
#endif
    `extT` exprWildcard
    `extT` patWildcard
  where
    exprPun :: LHsRecField GhcPs (LHsExpr GhcPs) -> LHsRecField GhcPs (LHsExpr GhcPs)
    exprPun = punToField (HsVar noExtField)
    patPun :: LHsRecField GhcPs (LPat GhcPs) -> LHsRecField GhcPs (LPat GhcPs)
    patPun = punToField (VarPat noExtField)
#if !MIN_VERSION_ghc(9,11,0)
    -- From GHC 9.12, the fields of a record update are 'HsRecField's, so 'exprPun' covers them
    updatePun :: RecUpdField -> RecUpdField
    updatePun = punToField (HsVar noExtField)
#endif

    exprWildcard :: LHsExpr GhcPs -> LHsExpr GhcPs
    exprWildcard expr@(L _ RecordCon{rcon_flds = flds0})
        | Just field <- wildcardField flds0
        , L l e@RecordCon{rcon_flds = flds} <- relativeRecord expr
        = L l e{rcon_flds = wildcardToField (HsVar noExtField) field flds}
    exprWildcard expr = expr

    patWildcard :: LPat GhcPs -> LPat GhcPs
    patWildcard pat@(L _ ConPat{pat_args = RecCon flds0})
        | Just field <- wildcardField flds0
        , L l p@ConPat{pat_args = RecCon flds} <- relativeRecord pat
        = L l p{pat_args = RecCon (wildcardToField (VarPat noExtField) field flds)}
    patWildcard pat = pat

    -- Turn the pun @field@ into @field = newName@
    punToField ::
        (LocatedN RdrName -> body) ->
        LocatedA (HsFieldBind lhs (LocatedA body)) ->
        LocatedA (HsFieldBind lhs (LocatedA body))
    punToField mkVar (L l bind)
        | hfbPun bind, isJust (sharedFieldAt (locA l)) =
            L l bind
                { hfbAnn = withEquals (hfbAnn bind)
                , hfbRHS = L noAnnSrcSpanDP1 (mkVar (newRdrName newName))
                , hfbPun = False
                }
    punToField _ fld = fld

    -- The field that the @..@ of a record stands for, if it is one with the renamed variable
    wildcardField :: HsRecFields GhcPs arg -> Maybe OccName
    wildcardField HsRecFields{rec_dotdot = Just (L dotdotLoc _)} =
        sharedFieldAt (dotdotSrcSpan dotdotLoc)
    wildcardField _ = Nothing

    -- Put @field = newName@ where the @..@ is, and the @..@ after it
    wildcardToField ::
        (LocatedN RdrName -> body) ->
        OccName ->
        HsRecFields GhcPs (LocatedA body) ->
        HsRecFields GhcPs (LocatedA body)
    wildcardToField mkVar field flds@HsRecFields{rec_flds = fields, rec_dotdot = Just (L dotdotLoc _)} =
        let newField = L (fieldAtDotdot dotdotLoc) HsFieldBind
                { hfbAnn = withEquals noAnn
                , hfbLHS = newFieldOcc (newRdrName field)
                , hfbRHS = L noAnnSrcSpanDP1 (mkVar (newRdrName newName))
                , hfbPun = False
                }
            fields' = fields ++ [newField]
            dotdot = L (dotdotAfterField newName dotdotLoc) (RecFieldsDotDot (length fields'))
        in flds{rec_flds = fields', rec_dotdot = Just dotdot}
    wildcardToField _ _ flds = flds

    sharedFieldAt :: SrcSpan -> Maybe OccName
    sharedFieldAt srcSpan = snd <$> List.find ((srcSpan `spanContains`) . fst) sharedFields

#if MIN_VERSION_ghc(9,11,0)
-- From GHC 9.12, the fields of a record update are 'HsRecField's
#elif MIN_VERSION_ghc(9,7,0)
type RecUpdField = LHsRecUpdField GhcPs GhcPs
#else
type RecUpdField = LHsRecUpdField GhcPs
#endif

-- | An unqualified name for a new node, printed where the node starts.
newRdrName :: OccName -> LocatedN RdrName
newRdrName occ = (if isSymOcc occ then parenthesizeName else id) $
    L (noAnnSrcSpanDP (SameLine 0)) (mkRdrUnqual occ)

-- | The field of a new field binding, printed where the field binding starts.
newFieldOcc :: LocatedN RdrName -> LFieldOcc GhcPs
newFieldOcc = L noAnnSrcSpanDP0 . mkFieldOcc

-- | Add an @=@, one space after the field, to the annotation of a field binding.
#if MIN_VERSION_ghc(9,11,0)
withEquals :: Maybe (EpToken "=") -> Maybe (EpToken "=")
withEquals _ = Just (EpTok (epl 1))
#elif MIN_VERSION_ghc(9,9,0)
withEquals :: [AddEpAnn] -> [AddEpAnn]
withEquals anns = anns ++ [AddEpAnn AnnEqual (epl 1)]
#else
withEquals :: EpAnn [AddEpAnn] -> EpAnn [AddEpAnn]
withEquals EpAnnNotUsed = EpAnn (anchorDP (SameLine 0)) [AddEpAnn AnnEqual (epl 1)] emptyComments
withEquals ann = (++ [AddEpAnn AnnEqual (epl 1)]) <$> ann
#endif

#if MIN_VERSION_ghc(9,9,0)
-- | Make the inside of a record relative, keeping the record where it is.
--
-- See Note [Renaming variables bound by puns and wildcards]
relativeRecord :: ExactPrint (LocatedA a) => LocatedA a -> LocatedA a
relativeRecord record@(L l _) = case makeDeltaAst record of
    L l' r -> L l'{entry = entry l} r

dotdotSrcSpan :: EpaLocation -> SrcSpan
dotdotSrcSpan = locA

-- | The annotation of a new field binding that takes the place of the @..@, with a comma after it.
fieldAtDotdot :: EpaLocation -> SrcSpanAnnA
fieldAtDotdot dotdotLoc = addComma (EpAnn dotdotLoc noAnn emptyComments)

-- | Where the @..@ goes after a new field binding with the given name.
--
-- See Note [Renaming variables bound by puns and wildcards]
dotdotAfterField :: OccName -> EpaLocation -> EpaLocation
dotdotAfterField _ _ = epl 1
#else
-- | The parsed source is relative already.
relativeRecord :: LocatedA a -> LocatedA a
relativeRecord = id

dotdotSrcSpan :: SrcSpan -> SrcSpan
dotdotSrcSpan = id

-- | The annotation of a new field binding that takes the place of the @..@, with a comma after it.
fieldAtDotdot :: SrcSpan -> SrcSpanAnnA
fieldAtDotdot dotdotSpan =
    addComma (SrcSpanAnn (EpAnn (spanAsAnchor dotdotSpan) mempty emptyComments) dotdotSpan)

-- | Where the @..@ goes after a new field binding with the given name: one space after the name
-- and the comma.
--
-- See Note [Renaming variables bound by puns and wildcards]
dotdotAfterField :: OccName -> SrcSpan -> SrcSpan
dotdotAfterField newName (RealSrcSpan dotdot bufSpan) =
    RealSrcSpan (mkRealSrcSpan (column (shift + 1)) (column (shift + 3))) bufSpan
  where
    start = realSrcSpanStart dotdot
    column n = mkRealSrcLoc (srcLocFile start) (srcLocLine start) (srcLocCol start + n)
    -- The printed name, with parentheses for an operator, and the comma
    shift = length (occNameString newName) + (if isSymOcc newName then 2 else 0) + 1
dotdotAfterField _ dotdot = dotdot
#endif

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

-- | The names at a position, and those of them that are record fields there, like
-- the field of a pun or of a record wildcard.
getNamesAndFieldsAtPos :: MonadIO m => IdeState -> NormalizedFilePath -> Position -> ExceptT PluginError m ([Name], [Name])
getNamesAndFieldsAtPos state nfp pos = do
    HAR{hieAst} <- handleGetHieAst state nfp
    let idents = concat $ pointCommand hieAst pos (M.toList . getNodeIds)
    pure ( [n | (Right n, _) <- idents]
         , [n | (Right n, details) <- idents, any isRecField (identInfo details)]
         )
  where
    isRecField RecField{} = True
    isRecField _          = False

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
