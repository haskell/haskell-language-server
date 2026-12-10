{-# LANGUAGE NamedFieldPuns #-}

module RecordUpdatePun () where

data Foo = Foo { field :: Int, other :: Bool }

setField :: Int -> Foo -> Foo
setField bleh foo = foo {field = bleh, other = True}
