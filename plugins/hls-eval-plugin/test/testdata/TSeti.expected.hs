module TSeti where

import           Data.String (IsString (..))

newtype Name = Name String

instance IsString Name where
  fromString = Name

greet :: Name -> String
greet (Name n) = "Hello, " ++ n

-- $setup
-- >>> :seti -XOverloadedStrings

-- >>> greet "Haskell"
-- "Hello, Haskell"
