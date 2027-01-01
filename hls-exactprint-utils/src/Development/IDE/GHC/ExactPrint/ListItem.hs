{-# LANGUAGE CPP #-}

-- | Edits to comma-separated lists of exact-print items.
module Development.IDE.GHC.ExactPrint.ListItem
  ( withCommas
  , appendListItem
  , prependListItem
  , mapMaybeListItems
  , filterListItems
  , trailingCommaSpan
  )
where

import           Control.Lens                    (_last, over)
import           Control.Monad                   (guard)
import           Data.Bifunctor                  (first)
import           Data.List                       (find)
import           Data.Maybe                      (listToMaybe, mapMaybe)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Orphans     ()
#if MIN_VERSION_ghc(9,11,0)
import           GHC                             (EpAnn (..), EpToken (..),
                                                  EpaLocation' (..),
                                                  SrcSpanAnnA, TrailingAnn (..))
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                             (EpAnn (..), EpaLocation' (..),
                                                  SrcSpanAnnA, TrailingAnn (..))
#else
import           GHC                             (EpAnn (..), EpaLocation (..),
                                                  SrcSpanAnn' (..), SrcSpanAnnA,
                                                  TrailingAnn (..))
#endif
import           Language.Haskell.GHC.ExactPrint (addComma, getEntryDP,
                                                  setEntryDP)

-- | Add a trailing comma to every element but the last.
withCommas :: [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
withCommas []       = []
withCommas [x]      = [x]
withCommas (x : xs) = first ensureTrailingComma x : withCommas xs

-- | Append an item to a comma-separated list.
appendListItem :: LocatedAn AnnListItem a -> [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
appendListItem item items = items' ++ [setEntryDP (first itemSep item) sameLine]
  where
    sameLine = SameLine $ if null items then 0 else 1
    (items', itemSep)
      | endsInComma items = (items, separatorOf items)
      | otherwise = (over _last (first (separatorOf items)) items, removeTrailingCommaAnn)

-- | Prepend an item to a comma-separated list.
prependListItem :: LocatedAn AnnListItem a -> [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
prependListItem item [] = [item]
prependListItem item (x : xs) = first (separatorOf (x : xs)) item : setEntryDP x (SameLine 1) : xs

mapMaybeListItems ::
  (LocatedAn AnnListItem a -> Maybe (LocatedAn AnnListItem a)) ->
  [LocatedAn AnnListItem a] ->
  [LocatedAn AnnListItem a]
mapMaybeListItems _ [] = []
mapMaybeListItems f items@(x : xs) = fixLast $ case (f x, mapMaybe f xs) of
  (Just x', rest)   -> x' : rest
  (Nothing, y : ys) -> setEntryDP y (getEntryDP x) : ys
  (Nothing, [])     -> []
  where
    fixLast
      | endsInComma items = id
      | otherwise = over _last (first removeTrailingCommaAnn)

filterListItems :: (LocatedAn AnnListItem a -> Bool) -> [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
filterListItems p = mapMaybeListItems (\x -> x <$ guard (p x))

endsInComma :: [LocatedAn AnnListItem a] -> Bool
endsInComma items = any (any isCommaAnn . trailingAnns . getAnn) (take 1 (reverse items))

separatorOf :: [LocatedAn AnnListItem a] -> SrcSpanAnnA -> SrcSpanAnnA
separatorOf items = maybe ensureTrailingComma withTrailingComma separator
  where
    separator = find isDeltaComma $ concatMap (trailingAnns . getAnn) items

isCommaAnn :: TrailingAnn -> Bool
isCommaAnn AddCommaAnn {} = True
isCommaAnn _              = False

isDeltaComma :: TrailingAnn -> Bool
#if MIN_VERSION_ghc(9,11,0)
isDeltaComma (AddCommaAnn (EpTok EpaDelta{})) = True
#else
isDeltaComma (AddCommaAnn EpaDelta{})         = True
#endif
isDeltaComma _                                = False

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
    commaSpan (AddCommaAnn (EpaSpan (RealSrcSpan sp _)))         = Just sp
#else
    commaSpan (AddCommaAnn (EpaSpan sp _))                       = Just sp
#endif
    commaSpan _                                                  = Nothing

trailingAnns :: SrcSpanAnnA -> [TrailingAnn]
#if MIN_VERSION_ghc(9,9,0)
trailingAnns (EpAnn _ (AnnListItem as) _) = as
#else
trailingAnns sa = case ann sa of
  EpAnn _ (AnnListItem as) _ -> as
  _                          -> []
#endif

overTrailingAnns :: ([TrailingAnn] -> [TrailingAnn]) -> SrcSpanAnnA -> SrcSpanAnnA
#if MIN_VERSION_ghc(9,9,0)
overTrailingAnns f (EpAnn anc (AnnListItem as) cs) = EpAnn anc (AnnListItem (f as)) cs
#else
overTrailingAnns _ it@(SrcSpanAnn EpAnnNotUsed _) = it
overTrailingAnns f (SrcSpanAnn (EpAnn anc (AnnListItem as) cs) l) =
  SrcSpanAnn (EpAnn anc (AnnListItem (f as)) cs) l
#endif

stripComments :: TrailingAnn -> TrailingAnn
#if MIN_VERSION_ghc(9,11,0)
stripComments (AddCommaAnn (EpTok (EpaDelta s dp _))) = AddCommaAnn (EpTok (EpaDelta s dp []))
#else
stripComments (AddCommaAnn (EpaDelta dp _)) = AddCommaAnn (EpaDelta dp [])
#endif
stripComments other = other

removeTrailingCommaAnn :: SrcSpanAnnA -> SrcSpanAnnA
removeTrailingCommaAnn = overTrailingAnns (filter (not . isCommaAnn))

ensureTrailingComma :: SrcSpanAnnA -> SrcSpanAnnA
ensureTrailingComma ann
  | any isCommaAnn (trailingAnns ann) = ann
  | otherwise = addComma ann

withTrailingComma :: TrailingAnn -> SrcSpanAnnA -> SrcSpanAnnA
withTrailingComma c ann =
  ensureTrailingComma $
    overTrailingAnns (\as -> filter (not . isCommaAnn) as ++ [stripComments c]) ann
