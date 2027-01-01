{-# LANGUAGE CPP #-}

-- | Builders for fresh import/export items with annotations.
module Development.IDE.GHC.ExactPrint.IE
  ( -- * Names
    WrapKind (..)
  , mkWrappedName
  , mkIEName
    -- * Building
  , mkIEVar
  , mkIEThingWith
    -- * Inspecting
  , ieHeadIs
  , ieParentIs
  , ieListsChild
    -- * Editing
  , addIEChild
  , removeIEChild
  ) where

import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Compat.Util           (FastString)
import           Development.IDE.GHC.ExactPrint.Annotation (parenthesizeName)
import           Development.IDE.GHC.ExactPrint.ListItem   (appendListItem,
                                                            filterListItems,
                                                            withCommas)
import           Development.IDE.GHC.Orphans               ()
import           GHC                                       (LocatedN)
import           Language.Haskell.GHC.ExactPrint           (d0, d1, setEntryDP)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                                       (EpToken (..))
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                                       (AddEpAnn (..))
#else
import           GHC                                       (AddEpAnn (..),
                                                            EpAnn, addAnns,
                                                            emptyComments)
#endif

data WrapKind = WrapPlain | WrapPattern | WrapType

mkIEName :: RdrName -> LIEWrappedName GhcPs
mkIEName = mkWrappedName WrapPlain

-- | Wrap an 'RdrName' as an import/export item.
mkWrappedName :: WrapKind -> RdrName -> LIEWrappedName GhcPs
mkWrappedName kind rdr =
  reLocA $ L noSrcSpan $ case kind of
    WrapPlain   -> IEName noExtField plainName
    WrapPattern -> IEPattern keywordTok spacedName
    WrapType    -> IEType keywordTok spacedName
  where
    plainName = parenthesizeOperator (reLocA (L noSrcSpan rdr))
    spacedName = setEntryDP plainName (SameLine 1)
    keywordTok =
#if MIN_VERSION_ghc(9,11,0)
      EpTok d0
#else
      d0
#endif

parenthesizeOperator :: LocatedN RdrName -> LocatedN RdrName
parenthesizeOperator ln
  | isSymOcc (rdrNameOcc (unLoc ln)) = parenthesizeName ln
  | otherwise = ln

lieWrappedNameFS :: LIEWrappedName GhcPs -> FastString
lieWrappedNameFS = occNameFS . rdrNameOcc . ieWrappedName . unLoc

mkIEVar :: LIEWrappedName GhcPs -> LIE GhcPs
mkIEVar w =
  reLocA $ L noSrcSpan $ IEVar
#if MIN_VERSION_ghc(9,8,0)
    Nothing
#else
    noExtField
#endif
    w
#if MIN_VERSION_ghc(9,9,0)
    Nothing
#endif

-- | @T(c1, c2, ...)@.
mkIEThingWith :: LIEWrappedName GhcPs -> [LIEWrappedName GhcPs] -> LIE GhcPs
mkIEThingWith n cs =
  reLocA $ L noSrcSpan $ IEThingWith
#if MIN_VERSION_ghc(9,8,0)
    (Nothing, parenAnns)
#else
    parenAnns
#endif
    n
    NoIEWildcard
    (withCommas cs)
#if MIN_VERSION_ghc(9,9,0)
    Nothing
#endif

#if MIN_VERSION_ghc(9,11,0)
parenAnns :: IEThingWithAnns
parenAnns = (EpTok d1, NoEpTok, NoEpTok, EpTok d0)
#elif MIN_VERSION_ghc(9,9,0)
parenAnns :: [AddEpAnn]
parenAnns = [AddEpAnn AnnOpenP d1, AddEpAnn AnnCloseP d0]
#else
parenAnns :: EpAnn [AddEpAnn]
parenAnns = addAnns mempty [AddEpAnn AnnOpenP d1, AddEpAnn AnnCloseP d0] emptyComments
#endif

-- | Whether an entry's head is named @fs@, ignoring any module qualifier.
ieHeadIs :: FastString -> IE GhcPs -> Bool
ieHeadIs fs ie = case ieNames ie of
  n : _ -> occNameFS (rdrNameOcc n) == fs
  []    -> False

-- | Whether an entry is a @T@, @T(..)@ or @T(...)@ contains @fs@.
ieParentIs :: FastString -> IE GhcPs -> Bool
ieParentIs fs ie = case ie of
  IEThingAbs{}  -> ieHeadIs fs ie
  IEThingAll{}  -> ieHeadIs fs ie
  IEThingWith{} -> ieHeadIs fs ie
  _             -> False

-- | Whether a @T(...)@ entry lists the child called @fs@.
ieListsChild :: FastString -> IE GhcPs -> Bool
ieListsChild fs = any ((== fs) . lieWrappedNameFS) . maybe [] fst . thingWithChildren

-- | Add a child to a @T@ or @T(...)@ entry.
addIEChild :: LIEWrappedName GhcPs -> IE GhcPs -> Maybe (IE GhcPs)
addIEChild child ie = case ie of
#if MIN_VERSION_ghc(9,9,0)
  IEThingAbs x n docs -> Just (IEThingWith (withExtFromAbs x) n NoIEWildcard [child] docs)
#else
  IEThingAbs x n -> Just (IEThingWith (withExtFromAbs x) n NoIEWildcard [child])
#endif
  _ | Just (cs, setChildren) <- thingWithChildren ie
    , not (ieListsChild (lieWrappedNameFS child) ie)
    -> Just (setChildren (appendListItem child cs))
    | otherwise -> Nothing

-- | Remove the child called @fs@.
removeIEChild :: FastString -> IE GhcPs -> IE GhcPs
removeIEChild fs ie = case thingWithChildren ie of
  Just (cs, setChildren) | ieListsChild fs ie -> case filterListItems (not . isChild) cs of
    [] | Just abs' <- toThingAbs ie -> abs'
    kept                            -> setChildren kept
  _ -> ie
  where
    isChild = (== fs) . lieWrappedNameFS

thingWithChildren
  :: IE GhcPs -> Maybe ([LIEWrappedName GhcPs], [LIEWrappedName GhcPs] -> IE GhcPs)
#if MIN_VERSION_ghc(9,9,0)
thingWithChildren (IEThingWith x n w cs docs) = Just (cs, \cs' -> IEThingWith x n w cs' docs)
#else
thingWithChildren (IEThingWith x n w cs)      = Just (cs, \cs' -> IEThingWith x n w cs')
#endif
thingWithChildren _                           = Nothing

toThingAbs :: IE GhcPs -> Maybe (IE GhcPs)
#if MIN_VERSION_ghc(9,9,0)
toThingAbs (IEThingWith x n NoIEWildcard _ docs) = Just (IEThingAbs (absExtFromWith x) n docs)
#else
toThingAbs (IEThingWith x n NoIEWildcard _) = Just (IEThingAbs (absExtFromWith x) n)
#endif
toThingAbs _ = Nothing

-- The extension fields carry the WARNING pragma from 9.8 on.
withExtFromAbs :: XIEThingAbs GhcPs -> XIEThingWith GhcPs
absExtFromWith :: XIEThingWith GhcPs -> XIEThingAbs GhcPs
#if MIN_VERSION_ghc(9,11,0)
withExtFromAbs warn = (warn, parenAnns)
absExtFromWith (warn, _) = warn
#elif MIN_VERSION_ghc(9,8,0)
withExtFromAbs (warn, _) = (warn, parenAnns)
absExtFromWith (warn, _) = (warn, mempty)
#else
withExtFromAbs _ = parenAnns
absExtFromWith _ = mempty
#endif
