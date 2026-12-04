{-# LANGUAGE RecordWildCards #-}

data Foo = MkFoo { foo :: Int, baz :: Bool }

makeFoo :: Int -> Bool -> Foo
makeFoo bar baz = MkFoo {foo = bar, ..}
