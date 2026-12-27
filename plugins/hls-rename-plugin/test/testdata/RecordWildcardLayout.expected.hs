{-# LANGUAGE RecordWildCards #-}

data Foo = MkFoo { foo :: Int, bar :: Bool, baz :: Char }

makeFoo :: Int -> Bool -> Foo
makeFoo quux bar =
    MkFoo
        { baz = toEnum quux -- not an argument
        , foo = quux, ..
        }
