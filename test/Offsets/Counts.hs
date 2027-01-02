{-# LANGUAGE DeriveGeneric, TypeFamilies #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Counts (LastByte(..), LastOfPairs(..)) where

import Data.Word (Word8)
import Foreign.Storable.Generic (GStorable(..), Storable(..))
import Foreign.Storable.Generic.Tools (calcOffsets)
import Foreign.Storable.Generic.Tools.TypeFuns (sumArity)
import GHC.Generics (Generic, Rep)

-- A one-byte slot per constructor, indexed by the final tag.
data Tag = First | Last deriving Generic
newtype LastByte = LastByte Word8 deriving (Eq, Show)

-- Keep the read index boxed. The write lets GHC unbox the same
-- count directly before the lookup.
{-# NOINLINE lastTag #-}
lastTag :: Int
lastTag = sumArity (undefined :: Rep Tag ()) - 1

{-# NOINLINE writeSlot #-}
writeSlot :: Int
writeSlot = calcOffsets [(1, 1), (1, 1)] !! (sumArity (undefined :: Rep Tag ()) - 1)

instance GStorable LastByte where
  gsizeOf _ = sumArity (undefined :: Rep Tag ())
  galignment _ = 1
  gpeekByteOff p off =
    LastByte <$> peekByteOff p (off + calcOffsets [(1, 1), (1, 1)] !! lastTag)
  gpokeByteOff p off (LastByte x) =
    pokeByteOff p (off + writeSlot) x

-- Select the last byte in an array of two-byte records, one per tag.
data Triple = One | Two | Three deriving Generic
newtype LastOfPairs = LastOfPairs Word8 deriving (Eq, Show)

{-# NOINLINE finalPairByte #-}
finalPairByte :: Int
finalPairByte = sumArity (undefined :: Rep Triple ()) * 2 - 1

instance GStorable LastOfPairs where
  gsizeOf _ = 6
  galignment _ = 1
  gpeekByteOff p off =
    let slots = calcOffsets [(1, 1), (1, 1), (1, 1), (1, 1), (1, 1), (1, 1)]
    in LastOfPairs <$> peekByteOff p (off + slots !! finalPairByte)
  gpokeByteOff p off (LastOfPairs x) = pokeByteOff p (off + 5) x
