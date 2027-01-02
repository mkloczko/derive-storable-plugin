{-# LANGUAGE DeriveAnyClass, DeriveGeneric #-}
-- With only the library's sumtypes flag enabled, 0.3.1.0 can leave
-- unresolved layout methods. The remaining methods must still lint.
module Main where

import Control.Monad (forM_, unless)
import Data.Word
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Storable.Generic
import GHC.Generics (Generic)

data Inner = Inner Word8 Word32 deriving (Eq, Show, Generic, GStorable)
data Outer = Outer Word16 Inner Word32 deriving (Eq, Show, Generic, GStorable)
data Choice = A Word16 | B Inner | C Word8 deriving (Eq, Show, Generic, GStorable)

main :: IO ()
main = allocaBytesAligned 32 8 $ \p -> do
    let x = Inner 12 0x1234abcd
        outer = Outer 42 x 7
    pokeByteOff p 4 outer
    result <- peekByteOff p 4
    unless (result == outer) (fail "nested product")
    forM_ (zip [0..] [A 1, B x, C 9]) $ \(tag, value) -> do
        pokeByteOff p 4 value
        actual <- peekByteOff p 4
        roundTrip <- peekByteOff p 4
        unless (actual == (tag :: Word8) && roundTrip == value) (fail "sum round trip")
