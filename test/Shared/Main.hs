module Main where

import Control.Monad (unless)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Storable.Generic (GStorable(..), Storable(..))
import Foreign.Storable.Generic.Tools (calcOffsets)

-- Only one branch runs at each level. Fully expanding the shared
-- helpers before looking for offsets would build a tree with 4^10 leaves.
{-# INLINE step #-}
step :: (Int -> Int) -> Int -> Int
step f i = case i `mod` 4 of
  0 -> f i
  1 -> f (i + 1) - 1
  2 -> f (i + 2) - 2
  _ -> f (i + 3) - 3

-- The stable unfolding of h1 also refers to a shared constant.
{-# NOINLINE zero #-}
zero :: Int
zero = 0

h1, h2, h3, h4, h5, h6, h7, h8, h9, h10 :: Int -> Int
{-# INLINABLE h1 #-}
h1 i = step (+ zero) i
{-# NOINLINE h2 #-}
h2 i = step h1 i
{-# NOINLINE h3 #-}
h3 i = step h2 i
{-# NOINLINE h4 #-}
h4 i = step h3 i
{-# NOINLINE h5 #-}
h5 i = step h4 i
{-# NOINLINE h6 #-}
h6 i = step h5 i
{-# NOINLINE h7 #-}
h7 i = step h6 i
{-# NOINLINE h8 #-}
h8 i = step h7 i
{-# NOINLINE h9 #-}
h9 i = step h8 i
{-# NOINLINE h10 #-}
h10 i = step h9 i

newtype T = T Word8 deriving (Eq, Show)

instance GStorable T where
  gsizeOf _ = h10 1
  galignment _ = 1
  gpeekByteOff p off =
    let delta = calcOffsets [(h10 1, 1), (1, 1)] !! 1
    in T <$> peekByteOff p (h10 off + delta - 1)
  gpokeByteOff p off (T x) =
    let ix = off `mod` 2
    in pokeByteOff p (off - ix + calcOffsets [(1, 1), (1, 1)] !! h10 ix) x

main :: IO ()
main = allocaBytes 2 $ \p -> do
  gpokeByteOff p 0 (T 5)
  gpokeByteOff p 1 (T 7)
  unless (gsizeOf (T 5) == 1) (fail "shared size")
  x <- gpeekByteOff p 0
  y <- gpeekByteOff p 1
  unless ((x, y) == (T 5, T 7)) (fail "shared offsets")
