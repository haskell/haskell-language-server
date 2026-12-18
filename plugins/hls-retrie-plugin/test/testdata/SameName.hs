module SameName where

-- unrelated to the definition of the same name in CrossFileDef
e :: Maybe Int -> Int
e _ = 1

f :: Int
f = e (Just 7)
