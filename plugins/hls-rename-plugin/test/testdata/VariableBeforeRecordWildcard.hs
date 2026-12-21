{-# LANGUAGE RecordWildCards #-}
data Foo = Foo { a :: Int, b :: Bool }

mkFoo :: Int -> Bool -> Foo
mkFoo x b = Foo {a = x, ..}
