{-# LANGUAGE EmptyCase #-}
{-# OPTIONS_GHC -Wall -fmax-uncovered-patterns=99 #-}
module T where

data X = A
       | B

foo :: Maybe X -> Int
foo m = case m of
  Just A -> 0
  Just B -> 0
