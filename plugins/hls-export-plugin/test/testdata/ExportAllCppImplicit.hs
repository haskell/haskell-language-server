{-# LANGUAGE CPP #-}
module ExportAllCppImplicit where

foo :: Int
foo = 1

#ifndef EXAMPLE_FLAG
active :: Int
active = 2
#endif
