{-# LANGUAGE DeriveGeneric, DeriveAnyClass #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Payload where

import Data.Word (Word32)
import Foreign.Storable.Generic
import GHC.Generics (Generic)

-- Keep this top-level recursive helper visible in the Core for Pair.
{-# NOINLINE bytes #-}
bytes :: Int -> Int
bytes n | n <= 0    = 0
        | otherwise = sizeOf (0 :: Word32) + bytes (n - 1)

newtype Chunk = Chunk Word32 deriving (Eq, Show)

instance Storable Chunk where
  sizeOf _ = bytes 1
  alignment _ = alignment (0 :: Word32)
  peekByteOff p i = Chunk <$> peekByteOff p i
  pokeByteOff p i (Chunk x) = pokeByteOff p i x

data Pair = Pair Chunk Chunk deriving (Generic, GStorable, Eq, Show)
