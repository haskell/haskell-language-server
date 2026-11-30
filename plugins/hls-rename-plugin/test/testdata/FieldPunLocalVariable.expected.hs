{-# LANGUAGE NamedFieldPuns #-}

module FieldPunLocalVariable () where

newtype Foo = Foo { field :: Int }

unFoo :: Foo -> Int
unFoo Foo {field = bleh} = bleh
