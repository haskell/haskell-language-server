{-# LANGUAGE NamedFieldPuns #-}

module RecordUpdatePun () where

data Foo = Foo { field :: Int, other :: Bool }

setField :: Int -> Foo -> Foo
setField field foo = foo {field, other = True}
