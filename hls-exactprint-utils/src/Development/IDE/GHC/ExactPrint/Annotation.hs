{-# LANGUAGE CPP             #-}
{-# LANGUAGE RecordWildCards #-}

-- | Version-agnostic primitives for ghc-exactprint annotations, shared by the
-- refactor and export plugins.
module Development.IDE.GHC.ExactPrint.Annotation
  ( isCommaAnn
  , trailingAnns
  , trailingCommaSpan
  , overTrailingAnns
  , removeTrailingCommaAnn
  , ensureTrailingComma
  , withTrailingComma
  , withCommas
  , modifyAnns
  , addParens
  , parenthesizeName
  , noAnnSrcSpanDP
  , noAnnSrcSpanDP0
  , noAnnSrcSpanDP1
#if !MIN_VERSION_ghc(9,9,0)
  , anchorDP
#endif
  ) where

import           Data.Bifunctor                  (first)
import           Data.Maybe                      (listToMaybe, mapMaybe)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Orphans     ()
import           GHC                             (LocatedN)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                             (DeltaPos (..), EpAnn (..),
                                                  EpToken (..),
                                                  EpaLocation' (..),
                                                  NameAdornment (..), NoAnn,
                                                  SrcSpanAnnA, TrailingAnn (..))
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                             (DeltaPos (..), EpAnn (..),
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
import           Language.Haskell.GHC.ExactPrint (addComma, d0)
import qualified Language.Haskell.GHC.ExactPrint as EP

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

-- | Where the parser found the comma after an item, if there is one.
-- This needs the parser's own annotations: it is 'Nothing' on a tree whose
-- positions were made relative, e.g. by 'makeDeltaAst' or an exactprint edit.
trailingCommaSpan :: SrcSpanAnnA -> Maybe RealSrcSpan
trailingCommaSpan = listToMaybe . mapMaybe commaSpan . trailingAnns
  where
    -- The comma's location is an 'EpToken' from 9.11 on, and before 9.9 an
    -- 'EpaSpan' holds a 'RealSrcSpan' directly.
#if MIN_VERSION_ghc(9,11,0)
    commaSpan (AddCommaAnn (EpTok (EpaSpan (RealSrcSpan sp _)))) = Just sp
#elif MIN_VERSION_ghc(9,9,0)
    commaSpan (AddCommaAnn (EpaSpan (RealSrcSpan sp _))) = Just sp
#else
    commaSpan (AddCommaAnn (EpaSpan sp _)) = Just sp
#endif
    commaSpan _ = Nothing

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

-- | Replace an item's trailing comma with @c@, preserving its delta.
withTrailingComma :: TrailingAnn -> SrcSpanAnnA -> SrcSpanAnnA
withTrailingComma c = overTrailingAnns (\as -> filter (not . isCommaAnn) as ++ [c])

modifyAnns :: LocatedAn a ast -> (a -> a) -> LocatedAn a ast
#if MIN_VERSION_ghc(9,9,0)
modifyAnns x f = first (fmap f) x
#else
modifyAnns x f = first ((fmap . fmap) f) x
#endif

addParens :: Bool -> NameAnn -> NameAnn
#if MIN_VERSION_ghc(9,11,0)
addParens True it@NameAnn{} =
  it{nann_adornment = NameParens (EpTok d0) (EpTok d0) }
addParens True it@NameAnnCommas{} =
  it{nann_adornment = NameParens (EpTok d0) (EpTok d0) }
addParens True it@NameAnnOnly{} =
  it{nann_adornment = NameParens (EpTok d0) (EpTok d0) }
addParens True it@NameAnnTrailing{} =
  NameAnn{nann_adornment = NameParens (EpTok d0) (EpTok d0), nann_name = d0, nann_trailing = nann_trailing it}
#else
addParens True it@NameAnn{} =
  it{nann_adornment = NameParens, nann_open=d0, nann_close=d0 }
addParens True it@NameAnnCommas{} =
  it{nann_adornment = NameParens, nann_open=d0, nann_close=d0 }
addParens True it@NameAnnOnly{} =
  it{nann_adornment = NameParens, nann_open=d0, nann_close=d0 }
addParens True NameAnnTrailing{..} =
  NameAnn{nann_adornment = NameParens, nann_open=d0, nann_close=d0, nann_name = d0, ..}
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

noAnnSrcSpanDP0 :: (NoAnn ann) => EpAnn ann
noAnnSrcSpanDP0 = EP.noAnnSrcSpanDP0

noAnnSrcSpanDP1 :: (NoAnn ann) => EpAnn ann
noAnnSrcSpanDP1 = EP.noAnnSrcSpanDP1
#else
noAnnSrcSpanDP :: Monoid ann => DeltaPos -> SrcSpanAnn' (EpAnn ann)
noAnnSrcSpanDP = EP.noAnnSrcSpanDP generatedSrcSpan

noAnnSrcSpanDP0 :: Monoid ann => SrcSpanAnn' (EpAnn ann)
noAnnSrcSpanDP0 = EP.noAnnSrcSpanDP0 generatedSrcSpan

noAnnSrcSpanDP1 :: Monoid ann => SrcSpanAnn' (EpAnn ann)
noAnnSrcSpanDP1 = EP.noAnnSrcSpanDP1 generatedSrcSpan
#endif
