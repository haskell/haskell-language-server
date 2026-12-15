module RenderActions where

-- | Print a message to the console
printMessage :: String -> IO ()
printMessage msg = putStrLn msg

-- | Write text to a file
writeToFile :: FilePath -> String -> IO ()
writeToFile fp content = writeFile fp content

-- | Append text to a file
appendToFile :: FilePath -> String -> IO ()
appendToFile fp content = appendFile fp content 