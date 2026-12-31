{-# LANGUAGE CPP #-}
module Main where

import Control.Monad (unless)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (plusPtr)
import Foreign.Storable
import Foreign.Storable.Generic ()
import TestCases
import TestCasesOptimized

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label want got = unless (want == got) $
    fail (label ++ " expected " ++ show want ++ ", got " ++ show got)

-- Write through both interfaces into a buffer with known padding. Guard
-- bytes on either side also catch writes that ignore the supplied offset.
image :: (Eq a, Show a, Storable a) => a -> IO (Int, Int, [Word8])
image x = allocaBytesAligned len guard $ \p -> do
    let q = p `plusPtr` guard
        encode write readBack = do
            fillBytes p 0x5a len
            write
            bytes <- peekArray len p
            expect (show x ++ " prefix") canary (take guard bytes)
            expect (show x ++ " suffix") canary (drop (guard + n) bytes)
            expect "round trip" x =<< readBack
            return (take n (drop guard bytes))
    plain <- encode (poke q x) (peek q)
    indexed <- encode (pokeByteOff p guard x) (peekByteOff p guard)
    expect (show x ++ " byte offset") plain indexed
    return (n, alignment x, plain)
  where
    n = sizeOf x
    guard = max 8 (alignment x)
    len = n + 2 * guard
    canary = replicate guard 0x5a

check :: (Eq a, Show a, Storable a, Eq b, Show b, Storable b, Eq c, Show c, Storable c)
      => a -> b -> c -> IO ()
check manual generic optimized = do
    reference <- image manual
    expect (show generic) reference =<< image generic
    expect (show optimized) reference =<< image optimized

main :: IO ()
main = do
    check c1hw_def c1_def c1o_def
    check c2hw_def c2_def c2o_def
    check c3hw_def c3_def c3o_def
    check c4hw_def c4_def c4o_def
    check c5hw_def c5_def c5o_def
#ifdef GSTORABLE_SUMTYPES
    check s1hw_def s1_def s1o_def
    check (S1hwb (-15)) (S1b (-15)) (S1Ob (-15))
    check (S2hwa 31 67890 (-4)) (S2a 31 67890 (-4)) (S2Oa 31 67890 (-4))
    check s2hw_def s2_def s2o_def
    check (S2hwc (-42) 5 987 32) (S2c (-42) 5 987 32) (S2Oc (-42) 5 987 32)
    check (S2hwd s1hw_def (S1hwb (-15))) (S2d s1_def (S1b (-15))) (S2Od s1o_def (S1Ob (-15)))
#endif
