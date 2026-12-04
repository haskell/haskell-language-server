{-# LANGUAGE CPP #-}

module Ide.Plugin.Export.ExactPrint
  ( LExportList
  , renderExport
  , appendIE
  , removeMatchingIE
  , addCtorUnderParent
  , removeCtorUnderParent
  , printExportList
  , freshCtorEntry
  ) where

import           Control.Monad                             (guard)
import           Data.Text                                 (Text)
import qualified Data.Text                                 as T
import           Data.Traversable                          (mapAccumM)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.ExactPrint.Annotation (appendListItem,
                                                            removeListItem)
import           Development.IDE.GHC.ExactPrint.IE         (appendIEChild,
                                                            ieThingWith,
                                                            lieWrappedNameFS,
                                                            parentNameIs,
                                                            parseIE,
                                                            rdrNameFS)
import           Development.IDE.GHC.Orphans               ()
import           Development.IDE.GHC.Util                  (printRdrName)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                                       (DeltaPos (..),
                                                            LocatedLI)
#else
import           GHC                                       (DeltaPos (..),
                                                            LocatedL)
#endif
import           Ide.Plugin.Export.Cursor                  (ExportFlavor (..))
import           Language.Haskell.GHC.ExactPrint           (exactPrint,
                                                            setEntryDP)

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

renderTypeWith :: RdrName -> [RdrName] -> Text
renderTypeWith parent ctors =
  T.pack (printRdrName parent) <> " (" <> T.intercalate ", " (T.pack . printRdrName <$> ctors) <> ")"

appendIE :: LIE GhcPs -> LExportList -> LExportList
appendIE item (L l items) = L l (appendListItem item items)

removeMatchingIE :: (IE GhcPs -> Bool) -> LExportList -> Maybe LExportList
removeMatchingIE p (L l items) = L l <$> removeListItem (p . unLoc) items

-- | 'Nothing' iff @ctor@ is already exported (via @T(..)@ or @T(...,ctor,...)@).
addCtorUnderParent ::
  DynFlags ->
  -- | parent
  RdrName ->
  -- | ctor
  RdrName ->
  LExportList ->
  Maybe LExportList
addCtorUnderParent dflags parent ctor lst@(L l items) = do
  newThing <- parseIE dflags (renderTypeWith parent [ctor])
  (_, [newChild], _) <- ieThingWith (unLoc newThing)
  case ctorExportEdit parent ctor items of
    AlreadyExported -> Nothing
    AppendParent    -> Just (appendIE newThing lst)
    UpgradeBare     -> Just (L l (map (transformParent (const (unLoc newThing))) items))
    AddChild        -> Just (L l (map (transformParent (appendIEChild newChild)) items))
  where
    transformParent f (L itemLoc ie)
      | parentNameIs (rdrNameFS parent) ie = L itemLoc (f ie)
      | otherwise = L itemLoc ie

-- | Remove @ctor@ from the export entries listing it under @parent@, or
-- 'Nothing' if none does. Removing the last child downgrades @T(ctor)@ to @T@.
removeCtorUnderParent ::
  DynFlags ->
  -- | parent
  RdrName ->
  -- | ctor
  RdrName ->
  LExportList ->
  Maybe LExportList
removeCtorUnderParent dflags parent ctor (L l items) = do
  (edited, items') <- mapAccumM dropCtor False items
  guard edited
  Just (L l items')
  where
    parentFS = rdrNameFS parent
    isCtor = (== rdrNameFS ctor) . lieWrappedNameFS

    dropCtor changed item@(L itemLoc ie)
      | parentNameIs parentFS ie
      , Just (thing, children, setChildren) <- ieThingWith ie
      , Just kept <- removeListItem isCtor children
      = (,) True . L itemLoc <$>
          if null kept
            then unLoc <$> parseIE dflags (T.strip (T.pack (exactPrint thing)))
            else Just (setChildren kept)
      | otherwise = Just (changed, item)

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
  | UpgradeBare
  | AddChild

ctorExportEdit :: RdrName -> RdrName -> [LIE GhcPs] -> CtorEdit
ctorExportEdit parent ctor = go
  where
    parentFS = rdrNameFS parent
    ctorFS = rdrNameFS ctor
    go [] = AppendParent
    go (L _ ie : rest)
      | parentNameIs parentFS ie = case ie of
          IEThingAll {} -> AlreadyExported
          IEThingAbs {} -> UpgradeBare
          _ | Just (_, cs, _) <- ieThingWith ie ->
                if any ((== ctorFS) . lieWrappedNameFS) cs then AlreadyExported else AddChild
            | otherwise -> go rest
      | otherwise = go rest
