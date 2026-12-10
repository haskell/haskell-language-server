{-# LANGUAGE RecordWildCards #-}

data Foo = MkFoo { foo :: Int, baz :: Bool }

getFoo :: Foo -> Int
getFoo MkFoo {foo = bar, ..} = bar
