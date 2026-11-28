{-# LANGUAGE TypeFamilies #-}
module Implicit where

something :: Int
something = 42

data family Fam a

data instance Fam Int = FamInt
