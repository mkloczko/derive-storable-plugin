{-# LANGUAGE MagicHash, TypeFamilies #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module AddressIndex (Addressed(..), firstSlot, secondSlot) where

import Data.Bits ((.&.))
import Data.Word (Word8)
import External (importedSlot)
import Foreign.Ptr (ptrToIntPtr)
import Foreign.Storable.Generic (GStorable(..), Storable(..))
import Foreign.Storable.Generic.Tools (calcOffsets)
import Foreign.Storable.Generic.Tools.TypeFuns (sumArity)
import GHC.Exts (Int(..), Ptr(..), addr2Int#, andI#)
import GHC.Generics (Rep)

-- The interpreter and the executable can give a string different
-- addresses. All slots must be computed in the executable, including
-- when the index also contains an inlined constructor count.
{-# NOINLINE firstSlot #-}
firstSlot :: Int
firstSlot = sumArity (undefined :: Rep Ordering ()) +
    (fromIntegral (ptrToIntPtr (Ptr "first slot"#)) .&. 127)

{-# NOINLINE secondSlot #-}
secondSlot :: Int
secondSlot = I# (andI# (addr2Int# "second slot"#) 127#)

data Addressed = Addressed Word8 Word8 Word8 deriving (Eq, Show)

instance GStorable Addressed where
  gsizeOf _ = 388
  galignment _ = 1
  gpeekByteOff p off =
    Addressed <$> peekByteOff p (off + calcOffsets (replicate 132 (1, 1)) !! firstSlot)
              <*> peekByteOff p (off + 132 + calcOffsets (replicate 128 (1, 1)) !! secondSlot)
              <*> peekByteOff p (off + 260 + calcOffsets (replicate 128 (1, 1)) !! importedSlot)
  gpokeByteOff p off (Addressed a b c) = do
    pokeByteOff p (off + firstSlot) a
    pokeByteOff p (off + 132 + secondSlot) b
    pokeByteOff p (off + 260 + importedSlot) c
