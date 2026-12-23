{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE RecordWildCards #-}

module NothingUsed where

data MyRec = MyRec
  { foo :: Int
  , bar :: Int
  }

convertMe :: MyRec -> String
convertMe MyRec {..} = "nothing"
