{-# LANGUAGE RecordWildCards #-}

data Foo = MkFoo { foo :: Int, bar :: Bool, baz :: Char }

makeFoo :: Int -> Bool -> Foo
makeFoo foo bar =
    MkFoo
        { baz = toEnum foo -- not an argument
        , ..
        }
