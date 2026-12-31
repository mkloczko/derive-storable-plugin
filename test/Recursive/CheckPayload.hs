{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Main where

import Control.Monad (unless)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (Storable (..))
import Payload

main :: IO ()
main = do
  let value = Pair (Chunk 3) (Chunk 42)
  unless (sizeOf value == 8 && alignment value == 4) (fail "layout")
  alloca $ \ptr -> do
    poke ptr value
    actual <- peek ptr
    unless (actual == value) (fail "round trip")
    print actual
