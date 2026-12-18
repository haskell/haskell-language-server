{-# LANGUAGE CPP #-}

-- | Edits to comma-separated lists of exact-print items.
module Development.IDE.GHC.ExactPrint.ListItem
  ( withCommas
  , appendListItem
  , prependListItem
  , mapMaybeListItems
  , filterListItems
  )
where

import           Control.Lens                    (_head, _last, over)
import           Control.Monad                   (guard)
import           Data.Bifunctor                  (first)
import           Data.Maybe                      (isJust, listToMaybe, mapMaybe)
import           Development.IDE.GHC.Compat
import           Development.IDE.GHC.Orphans     ()
#if MIN_VERSION_ghc(9,11,0)
import           GHC                             (EpAnn (..), EpToken (..),
                                                  EpaLocation' (..),
                                                  LEpaComment, SrcSpanAnnA,
                                                  TrailingAnn (..),
                                                  priorComments,
                                                  setPriorComments)
#elif MIN_VERSION_ghc(9,9,0)
import           GHC                             (EpAnn (..), EpaLocation' (..),
                                                  LEpaComment, SrcSpanAnnA,
                                                  TrailingAnn (..),
                                                  priorComments,
                                                  setPriorComments)
#else
import           GHC                             (Anchor (..),
                                                  AnchorOperation (..),
                                                  EpAnn (..), EpaLocation (..),
                                                  LEpaComment, SrcSpanAnn' (..),
                                                  SrcSpanAnnA, TrailingAnn (..),
                                                  priorComments,
                                                  setPriorComments)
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
mapMaybeListItems f items = fixLast $ case break (isJust . fst) [(f x, x) | x <- items] of
  ([], rest)                              -> afterFirst rest
  (removed@((_, x) : _), (Just y, _) : ys) ->
    afterFirst ((Just (moveToStart (getEntryDP x) (map snd removed) y), y) : ys)
  _                                       -> []
  where
    afterFirst ((Just x, _) : (Nothing, y) : ys) =
      afterFirst ((Just (first (inheritComments (getAnn y)) x), x) : ys)
    afterFirst ((Just x, _) : ys) = x : afterFirst ys
    afterFirst _ = []
    fixLast
      | endsInComma items = id
      | otherwise = over _last (first removeTrailingCommaAnn)

-- | Give an item the position of the removed items before it, and the comments
-- below them.
moveToStart :: DeltaPos -> [LocatedAn AnnListItem a] -> LocatedAn AnnListItem a -> LocatedAn AnnListItem a
moveToStart start removed item = case mapMaybe (commentsBelow . getAnn) removed of
  [] -> setEntryDP item start
  below@(_ : _) ->
    let (commaDP, _, _) = last below
        dp = withoutComma commaDP
        comments = over _head (setCommentDP start) (concat [cs | (_, cs, _) <- below])
        -- Before GHC 9.9, setEntryDP does not move the item's own first comment.
        prepend own = comments ++ over _head (setCommentDP dp) own
    in first (overPriorComments prepend) (setEntryDP item dp)
  where
    -- The comma started the line, now the item does.
    withoutComma commaDP = case (commaDP, getEntryDP item) of
      (DifferentLine l c, SameLine n) -> DifferentLine l (c + 1 + n)
      (_, dp)                         -> dp

-- | Move the comments below a removed item to the item before it. They bring
-- their comma, as the other one may end up inside a line comment.
inheritComments :: SrcSpanAnnA -> SrcSpanAnnA -> SrcSpanAnnA
inheritComments removed = case commentsBelow removed of
  Just (_, cs, comma) -> overTrailingAnns $ map $ \a -> case viewComma a of
    Just (_, before, _) -> comma (before ++ cs)
    Nothing             -> a
  Nothing -> id

-- | The comma after an item, as in 'viewComma', with only the comments that
-- start below the item. One on the same line describes the item itself.
commentsBelow :: SrcSpanAnnA -> Maybe (DeltaPos, [LEpaComment], [LEpaComment] -> TrailingAnn)
commentsBelow ann = do
  (dp, cs, comma) <- listToMaybe (mapMaybe viewComma (trailingAnns ann))
  let below = dropWhile (not . onOwnLine) cs
  guard (not (null below))
  pure (dp, below, comma)

filterListItems :: (LocatedAn AnnListItem a -> Bool) -> [LocatedAn AnnListItem a] -> [LocatedAn AnnListItem a]
filterListItems p = mapMaybeListItems (\x -> x <$ guard (p x))

endsInComma :: [LocatedAn AnnListItem a] -> Bool
endsInComma items = any (any isCommaAnn . trailingAnns . getAnn) (take 1 (reverse items))

separatorOf :: [LocatedAn AnnListItem a] -> SrcSpanAnnA -> SrcSpanAnnA
separatorOf items = maybe ensureTrailingComma withTrailingComma separator
  where
    separator = listToMaybe
      [comma [] | (_, _, comma) <- mapMaybe viewComma (concatMap (trailingAnns . getAnn) items)]

isCommaAnn :: TrailingAnn -> Bool
isCommaAnn AddCommaAnn {} = True
isCommaAnn _              = False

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

-- | The position of a comma, the comments before it and how to replace them.
viewComma :: TrailingAnn -> Maybe (DeltaPos, [LEpaComment], [LEpaComment] -> TrailingAnn)
viewComma ann = case ann of
#if MIN_VERSION_ghc(9,11,0)
  AddCommaAnn (EpTok (EpaDelta s dp cs)) -> Just (dp, cs, AddCommaAnn . EpTok . EpaDelta s dp)
#else
  AddCommaAnn (EpaDelta dp cs) -> Just (dp, cs, AddCommaAnn . EpaDelta dp)
#endif
  _ -> Nothing

onOwnLine :: LEpaComment -> Bool
setCommentDP :: DeltaPos -> LEpaComment -> LEpaComment
#if MIN_VERSION_ghc(9,11,0)
onOwnLine (L anc _) = case anc of { EpaDelta _ DifferentLine{} _ -> True; _ -> False }
setCommentDP dp (L anc c) = L (case anc of { EpaDelta s _ x -> EpaDelta s dp x; _ -> anc }) c
#elif MIN_VERSION_ghc(9,9,0)
onOwnLine (L anc _) = case anc of { EpaDelta DifferentLine{} _ -> True; _ -> False }
setCommentDP dp (L anc c) = L (case anc of { EpaDelta _ x -> EpaDelta dp x; _ -> anc }) c
#else
onOwnLine (L anc _) = case anchor_op anc of { MovedAnchor DifferentLine{} -> True; _ -> False }
setCommentDP dp (L anc c) = L anc{anchor_op = MovedAnchor dp} c
#endif

overPriorComments :: ([LEpaComment] -> [LEpaComment]) -> SrcSpanAnnA -> SrcSpanAnnA
#if MIN_VERSION_ghc(9,9,0)
overPriorComments f (EpAnn anc as cs) = EpAnn anc as (setPriorComments cs (f (priorComments cs)))
#else
overPriorComments _ it@(SrcSpanAnn EpAnnNotUsed _) = it
overPriorComments f (SrcSpanAnn (EpAnn anc as cs) l) =
  SrcSpanAnn (EpAnn anc as (setPriorComments cs (f (priorComments cs)))) l
#endif

removeTrailingCommaAnn :: SrcSpanAnnA -> SrcSpanAnnA
removeTrailingCommaAnn = overTrailingAnns (filter (not . isCommaAnn))

ensureTrailingComma :: SrcSpanAnnA -> SrcSpanAnnA
ensureTrailingComma ann
  | any isCommaAnn (trailingAnns ann) = ann
  | otherwise = addComma ann

withTrailingComma :: TrailingAnn -> SrcSpanAnnA -> SrcSpanAnnA
withTrailingComma c ann =
  ensureTrailingComma $
    overTrailingAnns (\as -> filter (not . isCommaAnn) as ++ [c]) ann
