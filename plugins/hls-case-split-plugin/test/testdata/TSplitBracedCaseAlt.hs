foo :: Maybe Bool -> Int
foo m = case m of
      {       Just x -> 0; Nothing -> 1
      }
