module RecCon where

e :: Maybe Bool -> Bool
e Just{} = True
f :: Bool
f = e (Just True)

nested :: Maybe (Maybe Bool) -> Bool
nested (Just Just{}) = True

data Record = Record {field :: Bool}

makeRecord :: Bool -> Record
makeRecord value = Record {field = value}
