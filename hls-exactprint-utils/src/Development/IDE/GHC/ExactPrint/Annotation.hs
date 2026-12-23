{-# LANGUAGE CPP             #-}
{-# LANGUAGE RecordWildCards #-}

-- | Version-agnostic primitives for ghc-exactprint annotations, shared by the
-- refactor and export plugins.
module Development.IDE.GHC.ExactPrint.Annotation
  ( modifyAnns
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
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Orphans     ()
import           GHC                             (LocatedN)
#if MIN_VERSION_ghc(9,11,0)
import           GHC                             (EpAnn (..), EpToken (..),
                                                  NameAdornment (..), NoAnn)
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                             (EpAnn (..),
                                                  NameAdornment (..), NoAnn)
#else
import           GHC                             (Anchor (..),
                                                  AnchorOperation (..),
                                                  EpAnn (..),
                                                  NameAdornment (NameParens),
                                                  SrcSpanAnn' (..),
                                                  emptyComments, realSrcSpan)
import           GHC.Types.SrcLoc                (generatedSrcSpan)
#endif
import           Language.Haskell.GHC.ExactPrint (d0)
import qualified Language.Haskell.GHC.ExactPrint as EP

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
