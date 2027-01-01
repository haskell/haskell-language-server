module TRunners where

say :: String -> IO ()
say s = putStrLn ("said " ++ s)
