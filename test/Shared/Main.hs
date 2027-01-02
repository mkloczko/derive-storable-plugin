module Main where

import Control.Monad (unless)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Storable.Generic (GStorable(..), Storable(..))
import Foreign.Storable.Generic.Tools (calcOffsets)

-- Each level calls the previous polymorphic helper directly and via
-- three calls that GHC can float out as constants. Only one branch runs.
-- Expanding the whole chain before evaluation would make 4^10 calls.
{-# INLINE step #-}
step :: (Int -> Int) -> (Int -> Int) -> Int -> Int
step f g i = case i `mod` 4 of
  0 -> f i
  1 -> g 1 + i - 1
  2 -> g 2 + i - 2
  _ -> g 3 + i - 3

-- The stable unfolding of h1 also refers to a shared constant.
{-# NOINLINE zero #-}
zero :: Int
zero = 0

h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11 :: (a -> Int) -> a -> Int -> Int
{-# INLINABLE h1 #-}
h1 get x i = get x + zero + i
{-# NOINLINE h2 #-}
h2 get x i = step (h1 get x) (h1 id 0) i
{-# NOINLINE h3 #-}
h3 get x i = step (h2 get x) (h2 id 0) i
{-# NOINLINE h4 #-}
h4 get x i = step (h3 get x) (h3 id 0) i
{-# NOINLINE h5 #-}
h5 get x i = step (h4 get x) (h4 id 0) i
{-# NOINLINE h6 #-}
h6 get x i = step (h5 get x) (h5 id 0) i
{-# NOINLINE h7 #-}
h7 get x i = step (h6 get x) (h6 id 0) i
{-# NOINLINE h8 #-}
h8 get x i = step (h7 get x) (h7 id 0) i
{-# NOINLINE h9 #-}
h9 get x i = step (h8 get x) (h8 id 0) i
{-# NOINLINE h10 #-}
h10 get x i = step (h9 get x) (h9 id 0) i
{-# NOINLINE h11 #-}
h11 get x i = step (h10 get x) (h10 id 0) i

newtype T = T Word8 deriving (Eq, Show)

instance GStorable T where
  gsizeOf _ = h11 id 0 1
  galignment _ = h11 fromEnum True 0
  gpeekByteOff p off =
    let delta = calcOffsets [(h11 id 0 1, 1), (1, 1)] !! 1
    in T <$> peekByteOff p (h11 id 0 off + delta - 1)
  gpokeByteOff p off (T x) =
    let ix = off `mod` 2
    in pokeByteOff p (off - ix + calcOffsets [(1, 1), (1, 1)] !! h11 id 0 ix) x

main :: IO ()
main = allocaBytes 2 $ \p -> do
  gpokeByteOff p 0 (T 5)
  gpokeByteOff p 1 (T 7)
  unless (gsizeOf (T 5) == 1 && galignment (T 5) == 1) (fail "shared layout")
  x <- gpeekByteOff p 0
  y <- gpeekByteOff p 1
  unless ((x, y) == (T 5, T 7)) (fail "shared offsets")
