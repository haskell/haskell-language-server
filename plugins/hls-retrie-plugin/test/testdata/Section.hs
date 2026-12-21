module Section where

e :: Int -> Int
e x = x + 1

f :: [Int] -> [Int]
f = map (+ e 1)
