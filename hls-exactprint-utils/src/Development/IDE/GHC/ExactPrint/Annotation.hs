{-# LANGUAGE CPP             #-}
{-# LANGUAGE RecordWildCards #-}

-- | Version-agnostic primitives for ghc-exactprint annotations, shared by the
-- refactor and export plugins.
module Development.IDE.GHC.ExactPrint.Annotation
  ( epl
  , isCommaAnn
  , trailingAnns
  , overTrailingAnns
  , removeTrailingCommaAnn
  , ensureTrailingComma
  , withTrailingComma
  , withCommas
  , appendListItem
  , removeListItem
  , modifyAnns
  , addParens
  , parenthesizeName
  , noAnnSrcSpanDP
  , noAnnSrcSpanDP1
#if !MIN_VERSION_ghc(9,9,0)
  , anchorDP
#endif
  ) where

import           Control.Lens                    (_last, over)
import           Data.Bifunctor                  (first)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Orphans     ()
import           GHC                             (LocatedN)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                             (DeltaPos (..), EpAnn (..),
                                                  EpToken (..), EpaLocation,
                                                  EpaLocation' (..),
                                                  NameAdornment (..), NoAnn,
                                                  SrcSpanAnnA, TrailingAnn (..))
import           GHC.Types.SrcLoc                (UnhelpfulSpanReason (..))
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                             (DeltaPos (..), EpAnn (..),
                                                  EpaLocation,
                                                  EpaLocation' (..),
                                                  NameAdornment (..), NoAnn,
                                                  SrcSpanAnnA, TrailingAnn (..))
#else
import           GHC                             (Anchor (..),
                                                  AnchorOperation (..),
                                                  DeltaPos (..), EpAnn (..),
                                                  EpaLocation (..),
                                                  NameAdornment (NameParens),
                                                  SrcSpanAnn' (..), SrcSpanAnnA,
                                                  TrailingAnn (..),
                                                  emptyComments, realSrcSpan)
import           GHC.Types.SrcLoc                (generatedSrcSpan)
#endif
import           Data.Maybe                      (listToMaybe)
import           Language.Haskell.GHC.ExactPrint (addComma, getEntryDP,
                                                  setEntryDP)
import qualified Language.Haskell.GHC.ExactPrint as EP

-- | An entry delta of @n@ spaces on the same line.
epl :: Int -> EpaLocation
#if MIN_VERSION_ghc(9,11,0)
epl n = EpaDelta (UnhelpfulSpan UnhelpfulNoLocationInfo) (SameLine n) []
#else
epl n = EpaDelta (SameLine n) []
#endif

isCommaAnn :: TrailingAnn -> Bool
isCommaAnn AddCommaAnn{} = True
isCommaAnn _             = False

trailingAnns :: SrcSpanAnnA -> [TrailingAnn]
#if MIN_VERSION_ghc(9,9,0)
trailingAnns (EpAnn _ (AnnListItem as) _) = as
#else
trailingAnns sa = case ann sa of
  EpAnn _ (AnnListItem as) _ -> as
  _                          -> []
#endif

-- | Map over an item's trailing annotations, hiding the version-specific 'AnnListItem' shape.
overTrailingAnns :: ([TrailingAnn] -> [TrailingAnn]) -> SrcSpanAnnA -> SrcSpanAnnA
#if MIN_VERSION_ghc(9,9,0)
overTrailingAnns f (EpAnn anc (AnnListItem as) cs) = EpAnn anc (AnnListItem (f as)) cs
#else
overTrailingAnns _ it@(SrcSpanAnn EpAnnNotUsed _) = it
overTrailingAnns f (SrcSpanAnn (EpAnn anc (AnnListItem as) cs) l) =
  SrcSpanAnn (EpAnn anc (AnnListItem (f as)) cs) l
#endif

removeTrailingCommaAnn :: SrcSpanAnnA -> SrcSpanAnnA
removeTrailingCommaAnn = overTrailingAnns (filter (not . isCommaAnn))

ensureTrailingComma :: SrcSpanAnnA -> SrcSpanAnnA
ensureTrailingComma ann
  | any isCommaAnn (trailingAnns ann) = ann
  | otherwise = addComma ann

-- | Add a trailing comma to every element but the last.
withCommas :: [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
withCommas []           = []
withCommas [x]          = [x]
withCommas (L l e : xs) = L (ensureTrailingComma l) e : withCommas xs

-- | Append an item to a comma-separated list.
appendListItem :: LocatedAn AnnListItem a -> [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
appendListItem item items = over _last (first addSep) items ++ [newItem]
  where
    newItem = setEntryDP (first removeTrailingCommaAnn item) (SameLine (if null items then 0 else 1))
    addSep = maybe ensureTrailingComma withTrailingComma separator
    separator = listToMaybe [c | L ann _ <- items, c <- trailingAnns ann, isCommaAnn c]

-- | Drop the first element matching @p@.
removeListItem
  :: (LocatedAn AnnListItem a -> Bool)
  -> [LocatedAn AnnListItem a]
  -> Maybe [LocatedAn AnnListItem a]
removeListItem p items = case break p items of
  (_, [])               -> Nothing
  (pre, removed : post) ->
    let survivors = case (pre, post) of
          ([], next : rest) -> setEntryDP next (getEntryDP removed) : rest
          _                 -> pre ++ post
     in Just (over _last (first removeTrailingCommaAnn) survivors)

-- | Replace an item's trailing comma with @c@, preserving its delta.
withTrailingComma :: TrailingAnn -> SrcSpanAnnA -> SrcSpanAnnA
withTrailingComma c = overTrailingAnns (\as -> filter (not . isCommaAnn) as ++ [withoutComments c])
  where
    -- Drop comments preceding a comma, otherwise we print them twice.
#if MIN_VERSION_ghc(9,11,0)
    withoutComments (AddCommaAnn (EpTok (EpaDelta s dp _))) = AddCommaAnn (EpTok (EpaDelta s dp []))
#else
    withoutComments (AddCommaAnn (EpaDelta dp _)) = AddCommaAnn (EpaDelta dp [])
#endif
    withoutComments other = other

modifyAnns :: LocatedAn a ast -> (a -> a) -> LocatedAn a ast
#if MIN_VERSION_ghc(9,9,0)
modifyAnns x f = first (fmap f) x
#else
modifyAnns x f = first ((fmap . fmap) f) x
#endif

addParens :: Bool -> NameAnn -> NameAnn
#if MIN_VERSION_ghc(9,11,0)
addParens True it@NameAnn{} =
  it{nann_adornment = NameParens (EpTok (epl 0)) (EpTok (epl 0)) }
addParens True it@NameAnnCommas{} =
  it{nann_adornment = NameParens (EpTok (epl 0)) (EpTok (epl 0)) }
addParens True it@NameAnnOnly{} =
  it{nann_adornment = NameParens (EpTok (epl 0)) (EpTok (epl 0)) }
addParens True it@NameAnnTrailing{} =
  NameAnn{nann_adornment = NameParens (EpTok (epl 0)) (EpTok (epl 0)), nann_name = epl 0, nann_trailing = nann_trailing it}
#else
addParens True it@NameAnn{} =
  it{nann_adornment = NameParens, nann_open=epl 0, nann_close=epl 0 }
addParens True it@NameAnnCommas{} =
  it{nann_adornment = NameParens, nann_open=epl 0, nann_close=epl 0 }
addParens True it@NameAnnOnly{} =
  it{nann_adornment = NameParens, nann_open=epl 0, nann_close=epl 0 }
addParens True NameAnnTrailing{..} =
  NameAnn{nann_adornment = NameParens, nann_open=epl 0, nann_close=epl 0, nann_name = epl 0, ..}
#endif
addParens _ it = it

-- | Parenthesize an operator name for an export/import item, e.g. @(<|)@.
parenthesizeName :: LocatedN RdrName -> LocatedN RdrName
#if MIN_VERSION_ghc(9,9,0)
parenthesizeName ln = modifyAnns ln (addParens True)
#else
-- A freshly built name carries EpAnnNotUsed pre-9.9, giving 'addParens' no
-- NameAnn to act on, so install a concrete annotation first.
parenthesizeName (L (SrcSpanAnn ann l) rdr) =
    L (SrcSpanAnn (EpAnn anc (addParens True nameAnn) cs) l) rdr
  where
    (anc, nameAnn, cs) = case ann of
      EpAnn a n c  -> (a, n, c)
      EpAnnNotUsed -> (anchorDP (SameLine 0), NameAnnTrailing [], emptyComments)

-- | An anchor with no source position, printed at the given delta.
anchorDP :: DeltaPos -> Anchor
anchorDP dp = Anchor (realSrcSpan generatedSrcSpan) (MovedAnchor dp)
#endif

#if MIN_VERSION_ghc(9,9,0)
noAnnSrcSpanDP :: (NoAnn ann) => DeltaPos -> EpAnn ann
noAnnSrcSpanDP = EP.noAnnSrcSpanDP

noAnnSrcSpanDP1 :: (NoAnn ann) => EpAnn ann
noAnnSrcSpanDP1 = EP.noAnnSrcSpanDP1
#else
noAnnSrcSpanDP :: Monoid ann => DeltaPos -> SrcSpanAnn' (EpAnn ann)
noAnnSrcSpanDP = EP.noAnnSrcSpanDP generatedSrcSpan

noAnnSrcSpanDP1 :: Monoid ann => SrcSpanAnn' (EpAnn ann)
noAnnSrcSpanDP1 = EP.noAnnSrcSpanDP1 generatedSrcSpan
#endif
