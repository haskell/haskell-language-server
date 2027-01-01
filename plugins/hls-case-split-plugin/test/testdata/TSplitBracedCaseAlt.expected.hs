foo :: Maybe Bool -> Int
foo m = case m of
      {       Just False -> 0;
              Just True -> 0; Nothing -> 1
      }
