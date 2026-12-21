{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns      #-}
module Ide.Plugin.Retrie.CodeActions
  ( codeActionProvider
  , triviallySelectable
  ) where

import           Control.Lens.Operators
import           Control.Monad.Extra              (concatMapM, filterM)
import           Control.Monad.IO.Class
import           Control.Monad.Trans.Maybe
import           Data.Aeson
import           Data.Foldable                    (toList)
import           Data.Generics                    (GenericQ, everything,
                                                   everythingBut, extQ, listify,
                                                   mkQ)
import           Data.List.Extra                  (nubOrd)
import qualified Data.Map                         as Map
import           Data.Maybe                       (fromMaybe, isJust)
import qualified Data.Text                        as T
import           Development.IDE
import           Development.IDE.Core.Actions
import           Development.IDE.Core.PluginUtils
import           Development.IDE.Core.Shake
import           Development.IDE.GHC.Compat
import qualified Development.IDE.GHC.Compat.Util  as Util
import           Development.IDE.Spans.AtPoint
import           GHC.Iface.Ext.Types
import           Ide.Plugin.Error
import           Ide.Plugin.Retrie.Types
import           Ide.Plugin.Retrie.Utils
import           Ide.Types
import qualified Language.LSP.Protocol.Lens       as L
import           Language.LSP.Protocol.Message    as LSP
import           Language.LSP.Protocol.Types      as LSP
import           Retrie.Rewrites

getGroup :: TcModuleResult -> HsGroup GhcRn
#if MIN_VERSION_ghc(9,9,0)
getGroup (tmrRenamed -> (group,_,_,_,_)) = group
#else
getGroup (tmrRenamed -> (group,_,_,_))   = group
#endif

-- | Generate code actions for all of the supported transformations. Look in
-- the 'RenamedSource' for declarations at the given cursor position.
codeActionProvider :: PluginMethodHandler IdeState Method_TextDocumentCodeAction
codeActionProvider state _ (CodeActionParams _ _ doc currentRange _) = do
  let uri = doc ^. L.uri
  nfp <- getNormalizedFilePathE uri

  (tm, mapping) <- runActionE "retrie" state $ useWithStaleE TypeCheck nfp

  -- surface code actions at the cursor position, or the start of the
  -- selection. we could display code actions for everything within the
  -- selected range, but this quickly becomes hard to read.
  pos <- fromCurrentPositionE mapping (currentRange ^. L.start)

  let (mod, binds, rules, types) = getBinds tm
      retrieActions
        =  concatMap (suggestBinds uri pos mod) binds
        ++ concatMap (suggestRules uri pos mod) rules
        ++ concatMap (suggestTypes uri pos mod) types

  inlineActions <- liftIO $
    runIdeAction "retrie.suggestLocalBinds" (shakeExtras state) $
      concatMapM (suggestLocalBinds uri pos) binds

  pure $ InL [InR c | c <- retrieActions ++ inlineActions]

bindsToList :: HsValBinds GhcRn -> [LHsBind GhcRn]
bindsToList ValBinds{}                     = [] -- not produced by the renamer
bindsToList (XValBindsLR (NValBinds bs _)) = concatMap (toList . snd) bs

getBinds
  :: TcModuleResult
  -> ( Module
     , [LHsBind GhcRn]
     , [LRuleDecl GhcRn]
     , [LTyClDecl GhcRn]
     )
getBinds tm = (mod, binds, rules, types)
  where
    mod   = ms_mod (tmrModSummary tm)
    group = getGroup tm
    binds = bindsToList (hs_valds group)
    rules = concat [rds_rules | L _ HsRules{rds_rules} <- hs_ruleds group]
    types = concat [group_tyclds | TyClGroup{group_tyclds} <- hs_tyclds group]

-- | Creates a 'CodeAction' for the client to display.
mkCodeAction :: T.Text -> CodeActionKind -> RetrieResolveData -> CodeAction
mkCodeAction title kind resolveData =
  CodeAction
    { _title       = title
    , _kind        = Just kind
    , _diagnostics = Nothing
    , _isPreferred = Nothing
    , _disabled    = Nothing
    , _edit        = Nothing
    , _command     = Nothing
    , _data_       = Just (toJSON resolveData)
    }

-- | Suggest code actions for a top-level binding.
suggestBinds
  :: Uri
  -> Position
  -> Module
  -> LHsBind GhcRn
  -> [CodeAction]
suggestBinds uri pos mod (L _ FunBind{fun_id = L (locA -> l') name, fun_matches})
  | pos `isInsideSrcSpan` l'
  , triviallySelectable fun_matches
  -- Retrie converts argument patterns to expressions for both directions.
  -- Its conPatHelper throws on record constructor patterns.
  -- See https://github.com/facebookincubator/retrie/issues/28.
  , not $ any (hasRecordPattern . hsLMatchPats) (unLoc $ mg_alts fun_matches)
  , n <- printOutputable name
  , qn <- qualify mod (T.unpack n)
  = [ mkUnfoldAction uri n qn
    , mkFoldAction uri n qn
    ]
  where
    hasRecordPattern = everything (||) (False `mkQ` isRecordPattern)

    isRecordPattern :: Pat GhcRn -> Bool
    isRecordPattern ConPat{pat_args = RecCon{}} = True
    isRecordPattern _                           = False
suggestBinds _ _ _ _ = []

mkUnfoldAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkUnfoldAction uri n qn =
  mkCodeAction
    ("Unfold " <> n)
    CodeActionKind_RefactorInline
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = Unfold qn
      , site = Everywhere
      })

mkFoldAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkFoldAction uri n qn =
  mkCodeAction
    ("Fold " <> n)
    CodeActionKind_RefactorExtract
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = Fold qn
      , site = Everywhere
      })

-- | Whether the clause can be determined statically. If there are multiple
-- clauses or the clauses have guards then we cannot easily determine which
-- clause should be used in the rewrite.
triviallySelectable :: MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
triviallySelectable mg = case unLoc (mg_alts mg) of
  [L _ m] -> unguarded (m_grhss m) && (null . listify wildcardCon) m
  _       -> False
  where
    unguarded :: GRHSs GhcRn (LHsExpr GhcRn) -> Bool
    unguarded g = case toList (grhssGRHSs g) of
      [L _ (GRHS _ [] _)] -> True
      _                   -> False

    wildcardCon :: HsRecFields GhcRn (LHsExpr GhcRn) -> Bool
    wildcardCon = isJust . recDotDot

-- | Suggest code actions for a type declaration.
suggestTypes
  :: Uri
  -> Position
  -> Module
  -> LTyClDecl GhcRn
  -> [CodeAction]
suggestTypes uri pos mod (L (locA -> l') SynDecl{tcdLName})
  | pos `isInsideSrcSpan` l'
  , name <- printOutputable (unLocA tcdLName)
  , qn <- qualify mod (T.unpack name)
  = [ mkTypeForwardAction uri name qn
    , mkTypeBackwardsAction uri name qn
    ]
suggestTypes _ _ _ _ = []

mkTypeForwardAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkTypeForwardAction uri n qn =
  mkCodeAction
    ("Unfold " <> n)
    CodeActionKind_RefactorInline
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = TypeForward qn
      , site = Everywhere
      })

mkTypeBackwardsAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkTypeBackwardsAction uri n qn =
  mkCodeAction
    ("Fold " <> n)
    CodeActionKind_RefactorExtract
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = TypeBackward qn
      , site = Everywhere
      })

-- | Suggest code actions for rule declarations.
suggestRules
  :: Uri
  -> Position
  -> Module
  -> LRuleDecl GhcRn
  -> [CodeAction]
suggestRules uri pos mod (L (locA -> l') HsRule{rd_name = L _ rn})
  | pos `isInsideSrcSpan` l'
  , ruleName <- Util.unpackFS rn
  , qn <- qualify mod ruleName
  = [ mkRuleForwardAction uri (T.pack ruleName) qn
    , mkRuleBackwardAction uri (T.pack ruleName) qn
    ]
suggestRules _ _ _ _ = []

mkRuleForwardAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkRuleForwardAction uri n qn =
  mkCodeAction
    ("Apply rule " <> n <> " forward")
    CodeActionKind_Refactor
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = RuleForward qn
      , site = Everywhere
      })

mkRuleBackwardAction :: Uri -> T.Text -> QualifiedName -> CodeAction
mkRuleBackwardAction uri n qn =
  mkCodeAction
    ("Apply rule " <> n <> " backwards")
    CodeActionKind_Refactor
    (ResolveRunRetrie RunRetrieParams
      { originatingFile = uri
      , spec = RuleBackward qn
      , site = Everywhere
      })

data InlineCandidate
  = LocalBinder Name Location -- ^ a let, or where binder
  | Usage Name Location -- ^ a reference
  deriving (Eq, Ord)

-- | Suggest "Inline x" actions on local binders and variables.
suggestLocalBinds :: Uri -> Position -> LHsBind GhcRn -> IdeAction [CodeAction]
suggestLocalBinds uri pos bind = concatMapM toCodeAction (nubOrd candidates)
  where
    -- syb traversal to figure out all the local binders and vars, pruning
    -- subtrees that do not contain the cursor.
    candidates =
      everythingBut (<>) (\ x -> (candidate pos x, prune pos x)) bind

    -- turn each candidate into a 'CodeAction'
    toCodeAction (LocalBinder name loc) =
      pure [mkInlineAction uri (printOutputable name) Everywhere loc]
    toCodeAction (Usage name loc) = do
      locations <- lookupDefs name
      -- exclude things we cannot inline
      defs <- filterM (equationBound name) locations
      pure $ map (mkInlineAction uri (printOutputable name) (Site loc)) defs

-- | Query that returns variables or local binders at the cursor.
candidate :: Position -> GenericQ [InlineCandidate]
candidate pos = [] `mkQ` use `extQ` binder
  where
    use :: HsExpr GhcRn -> [InlineCandidate]
    use (HsVar _ v)
      | pos `isInsideSrcSpan` getLocA v
      , Just site <- srcSpanToLocation (getLocA v)
      = [Usage (getName (unLoc v)) site]
    use _ = []

    binder :: HsBind GhcRn -> [InlineCandidate]
    binder FunBind{fun_id}
      | isInternalName (unLoc fun_id)
      , pos `isInsideSrcSpan` getLocA fun_id
      , Just site <- srcSpanToLocation (getLocA fun_id)
      = [LocalBinder (unLoc fun_id) site]
    binder _ = []

-- | True if the subtree does not contain the cursor.
prune :: Position -> GenericQ Bool
prune pos =
  False
    `mkQ` (outside @(HsBind GhcRn) pos)
    `extQ` (outside @(HsExpr GhcRn) pos)

outside :: Position -> LocatedA a -> Bool
outside pos x =
  -- nodes without a real span are considered outside, this is fine because
  -- we don't need to visit generated nodes
  not (pos `isInsideSrcSpan` getLocA x)

-- | Look up definition, returning an empty list on failure.
lookupDefs :: Name -> IdeAction [Location]
lookupDefs name = do
  ShakeExtras{withHieDb, hiedbWriter} <- askShake
  fromMaybe [] <$>
    nameToLocation withHieDb (lookupMod hiedbWriter) name

-- | Whether name is defined by a regular ValBind (i.e. it's not a class
-- method, field, constructor, pattern synonym, etc).
equationBound :: Name -> Location -> IdeAction Bool
equationBound name loc = fmap (fromMaybe False) $ runMaybeT $ do
    defFile <- hoistMaybe $
      uriToNormalizedFilePath $ toNormalizedUri $ loc ^. L.uri
    (HAR{refMap}, _) <- useWithStaleFastMT GetHieAst defFile
    -- occurrences of the name in the defining module
    let occs = Map.findWithDefault [] (Right name) refMap
    pure $ any (equation . identInfo . snd) occs
  where
    -- a record field's selector is also a RegularBind
    equation info = any isEquation info && not (any isField info)
    isEquation (ValBind RegularBind _ _) = True
    isEquation _                         = False
    isField RecField{} = True
    isField _          = False

mkInlineAction :: Uri -> T.Text -> SiteRestriction -> Location  -> CodeAction
mkInlineAction uri n site def =
  mkCodeAction
    ("Inline " <> n)
    CodeActionKind_RefactorInline
    (ResolveInlineThis RunRetrieInlineThisParams
      { inlineIntoThisLocation = site
      , inlineTargetFile = uri
      , inlineFromThisLocation = def
      , inlineThisDefinition = n
      })
