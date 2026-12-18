{-# LANGUAGE CPP #-}

module Ide.Plugin.Export.ExactPrint
  ( LExportList
  , renderExport
  , parseIE
  , rdrNameFS
  , appendIE
  , removeMatchingIE
  , addCtorUnderParent
  , removeCtorUnderParent
  , printExportList
  , freshCtorEntry
  ) where

import           Control.Monad                           (guard)
import           Data.List                               (find)
import           Data.Maybe                              (fromMaybe)
import           Data.Text                               (Text)
import qualified Data.Text                               as T
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Compat.Util         (FastString)
import           Development.IDE.GHC.ExactPrint.IE       (addIEChild,
                                                          ieListsChild,
                                                          ieParentIs, mkIEName,
                                                          mkIEThingWith,
                                                          removeIEChild)
import           Development.IDE.GHC.ExactPrint.ListItem (appendListItem,
                                                          filterListItems)
import           Development.IDE.GHC.Orphans             ()
import           Development.IDE.GHC.Util                (printRdrName)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                                     (LocatedLI)
#else
import           GHC                                     (LocatedL)
#endif
import           Ide.Plugin.Export.Cursor                (ExportFlavor (..))
import           Language.Haskell.GHC.ExactPrint         (exactPrint,
                                                          makeDeltaAst,
                                                          setEntryDP)
import           Language.Haskell.GHC.ExactPrint.Parsers (parseWith)

-- | Located @[LIE GhcPs]@, the shape of an export list. Aliases either
-- 'LocatedL' (pre-9.12) or 'LocatedLI'.
#if MIN_VERSION_ghc(9,11,0)
type LExportList = LocatedLI [LIE GhcPs]
#else
type LExportList = LocatedL [LIE GhcPs]
#endif

renderExport :: ExportFlavor -> RdrName -> Text
renderExport flavor rdr = case flavor of
  ExportName    -> name
  ExportPattern -> "pattern " <> name
  ExportAbs     -> keyword <> name
  ExportAll     -> keyword <> name <> " (..)"
  where
    name = T.pack (printRdrName rdr)
    keyword
      | isSymOcc (rdrNameOcc rdr) = "type "
      | otherwise                 = ""

-- | Parse an export item using a fake module header.
parseIE :: DynFlags -> Text -> Maybe (LIE GhcPs)
parseIE dflags item =
  case parseWith dflags "" parseModule (T.unpack ("module M (" <> item <> ") where")) of
    Right ps | Just (L _ [ie]) <- hsmodExports (unLoc (makeDeltaAst ps)) -> Just ie
    _ -> Nothing

rdrNameFS :: RdrName -> FastString
rdrNameFS = occNameFS . rdrNameOcc

renderTypeWith :: RdrName -> [RdrName] -> Text
renderTypeWith parent ctors =
  T.pack (printRdrName parent) <> " (" <> T.intercalate ", " (T.pack . printRdrName <$> ctors) <> ")"

appendIE :: LIE GhcPs -> LExportList -> LExportList
appendIE item (L l items) = L l (appendListItem item items)

removeMatchingIE :: (IE GhcPs -> Bool) -> LExportList -> Maybe LExportList
removeMatchingIE p (L l items) = do
  guard (any (p . unLoc) items)
  Just (L l (filterListItems (not . p . unLoc) items))

-- | 'Nothing' iff @ctor@ is already exported (via @T(..)@ or @T(...,ctor,...)@).
addCtorUnderParent ::
  -- | parent
  RdrName ->
  -- | ctor
  RdrName ->
  LExportList ->
  Maybe LExportList
addCtorUnderParent parent ctor lst@(L l items) =
  case ctorExportEdit parent ctor items of
    AlreadyExported -> Nothing
    AppendParent    -> Just (appendIE (mkIEThingWith (mkIEName parent) [child]) lst)
    AddChild        -> Just (L l (map (fmap addChild) items))
  where
    child = mkIEName ctor
    addChild ie
      | ieParentIs (rdrNameFS parent) ie = fromMaybe ie (addIEChild child ie)
      | otherwise = ie

-- | Remove @ctor@ from the export entries listing it under @parent@, or
-- 'Nothing' if none does. Removing the last child turns @T(ctor)@ into @T@.
removeCtorUnderParent ::
  -- | parent
  RdrName ->
  -- | ctor
  RdrName ->
  LExportList ->
  Maybe LExportList
removeCtorUnderParent parent ctor (L l items) = do
  guard (any (listsCtor . unLoc) items)
  Just (L l (map (fmap dropCtor) items))
  where
    listsCtor ie = ieParentIs (rdrNameFS parent) ie && ieListsChild (rdrNameFS ctor) ie
    dropCtor ie
      | listsCtor ie = removeIEChild (rdrNameFS ctor) ie
      | otherwise = ie

printExportList :: LExportList -> Text
printExportList l = T.pack (exactPrint (setEntryDP l (SameLine 0)))

-- | A fresh @T(ctor)@ export entry rendered as text, or 'Nothing' if @ctor@ is
-- already exported in the parsed list.
--
-- Under CPP this adds a standalone entry so the splice doesn't reprint an
-- existing @T(...)@ span, which could collide with a directive.
freshCtorEntry :: RdrName -> RdrName -> [LIE GhcPs] -> Maybe Text
freshCtorEntry parent ctor items = case ctorExportEdit parent ctor items of
  AlreadyExported -> Nothing
  _               -> Just (renderTypeWith parent [ctor])

data CtorEdit
  = AlreadyExported
  | AppendParent
  | AddChild

ctorExportEdit :: RdrName -> RdrName -> [LIE GhcPs] -> CtorEdit
ctorExportEdit parent ctor items =
  case find (ieParentIs (rdrNameFS parent)) (map unLoc items) of
    Nothing           -> AppendParent
    Just IEThingAll{} -> AlreadyExported
    Just ie
      | ieListsChild (rdrNameFS ctor) ie -> AlreadyExported
      | otherwise                        -> AddChild
