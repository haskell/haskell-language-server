{-# LANGUAGE RecordWildCards #-}
data Foo = Foo { a :: Int, b :: Bool }

mkFoo :: Int -> Bool -> Foo
mkFoo renamed b = Foo {a = renamed, ..}
