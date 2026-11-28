module Ide.Plugin.Export.Cursor
  ( ExportFlavor (..)
  , UnderCursor (..)
  , locateUnderCursor
  , exportableEntities
  , exportsImplicitly
  ) where

import           Control.Applicative        ((<|>))
import           Data.Bifunctor             (second)
import           Data.Foldable              (toList)
import           Data.List                  (find)
import           Data.Maybe
import           Development.IDE
import           Development.IDE.GHC.Compat

-- | How a top-level entity is rendered in an export list.
data ExportFlavor
  = ExportName     -- ^ bare @x@. An operator is parenthesized with no @type@ keyword. Values and type synonyms.
  | ExportPattern  -- ^ @pattern X@.
  | ExportAbs      -- ^ bare @T@. An operator becomes @type (:<)@. Type and data families, and abstract types.
  | ExportAll      -- ^ @T(..)@. An operator becomes @type (:<)(..)@. Data, newtype, and class.
  deriving Eq

data UnderCursor
  = Decl ExportFlavor RdrName
  | Constructor RdrName RdrName
  | Header
  deriving Eq

locateUnderCursor :: Position -> ParsedSource -> Maybe UnderCursor
locateUnderCursor pos ps = classifyHeader pos (unLoc ps) <|> classifyInDecl
  where
    classifyInDecl = do
      L _ decl <- find (\(L l _) -> pos `isInsideSrcSpan` locA l) (hsmodDecls (unLoc ps))
      classifyDecl pos decl

classifyHeader :: Position -> HsModule GhcPs -> Maybe UnderCursor
classifyHeader pos mod = inName <|> inExports
  where
    -- Line-based, so the cursor anywhere on the @module ... where@ line counts.
    isIn :: HasSrcSpan a => Maybe a -> Maybe UnderCursor
    isIn el = el >>= \n -> if pos `isInsideSrcSpanLines` getLoc n then Just Header else Nothing
    inName = isIn $ hsmodName mod
    inExports = isIn $ hsmodExports mod

isInsideSrcSpanLines :: Position -> SrcSpan -> Bool
Position l _ `isInsideSrcSpanLines` r = case srcSpanToRange r of
  Just (Range (Position sl _) (Position el _)) -> sl <= l && l <= el
  _                                            -> False

declEntities :: HsDecl GhcPs -> [(ExportFlavor, LIdP GhcPs)]
declEntities = \case
  ValD _ (PatSynBind _ PSB {psb_id = lname}) -> [(ExportPattern, lname)]
  ValD _ FunBind {fun_id = lname}            -> [(ExportName, lname)]
  TyClD _ DataDecl {tcdLName = lname}        -> [(ExportAll, lname)]
  TyClD _ ClassDecl {tcdLName = lname}       -> [(ExportAll, lname)]
  TyClD _ SynDecl {tcdLName = lname}         -> [(ExportName, lname)]
  TyClD _ FamDecl {tcdFam = fam}             -> [(ExportAbs, fdLName fam)]
  ForD _ ForeignImport {fd_name = lname}     -> [(ExportName, lname)]
  _                                          -> []

exportableEntities :: HsDecl GhcPs -> [(ExportFlavor, RdrName)]
exportableEntities decl =
  let declared = map (second unLoc) (declEntities decl)
      values = case decl of
        ValD _ PatBind {pat_lhs = lhs} -> collectPatBinders CollNoDictBinders lhs
        ValD _ (PatSynBind _ PSB {psb_args = RecCon fields}) ->
          map (unLoc . recordPatSynPatVar) fields
        _ -> []
  in declared ++ map (ExportName,) values

-- | Whether the module exports something from the declaration implicitly.
exportsImplicitly :: HsDecl GhcPs -> Bool
exportsImplicitly = \case
  InstD _ DataFamInstD {}                                           -> True
  InstD _ ClsInstD {cid_inst = ClsInstDecl {cid_datafam_insts = is}} -> not (null is)
  SpliceD {}                                                        -> True
  _                                                                 -> False

classifyDecl :: Position -> HsDecl GhcPs -> Maybe UnderCursor
classifyDecl pos decl =
      listToMaybe [Decl flavor (unLoc n) | (flavor, n) <- declEntities decl, onName n]
  <|> typeSigUnderCursor
  <|> constructorUnderDecl
  where
    onName (L l _) = pos `isInsideSrcSpan` locA l
    -- A signature is not a definition (so not in 'declEntities'), but its name
    -- is still a valid place to call the export action from.
    typeSigUnderCursor = case decl of
      SigD _ (TypeSig _ names _) -> Decl ExportName . unLoc <$> find onName names
      _                          -> Nothing
    constructorUnderDecl = case decl of
      TyClD _ DataDecl {tcdLName = lname, tcdDataDefn = HsDataDefn {dd_cons = cons}}
        -> Constructor (unLoc lname) <$> constructorUnderCursor pos cons
      _ -> Nothing

constructorUnderCursor :: Position -> DataDefnCons (LConDecl GhcPs) -> Maybe RdrName
constructorUnderCursor pos cons =
  listToMaybe . mapMaybe nameAt $ extract_cons cons
  where
    nameAt (L _ cd) =
      listToMaybe [n | L l n <- conDeclNames cd, pos `isInsideSrcSpan` locA l]

    conDeclNames = \case
      ConDeclH98 {con_name = lname} -> [lname]
      ConDeclGADT {con_names = lnames} -> toList lnames
      _ -> []
