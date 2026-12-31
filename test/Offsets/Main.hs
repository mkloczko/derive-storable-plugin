{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Main where

import Control.Exception (ErrorCall, try)
import Control.Monad (forM_, unless)
import Data.Functor.Identity (Identity(..))
import Data.Word
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Storable.Generic (GStorable (..), Storable (..))
import Foreign.Storable.Generic.Tools (calcOffsets)
import Fallback (Late(..))
import Layout
import System.Environment (lookupEnv, setEnv)
import System.IO.Unsafe (unsafePerformIO)

expect :: (Eq a, Show a) => a -> a -> IO ()
expect want got = unless (want == got) (fail ("expected " ++ show want ++ ", got " ++ show got))

-- A custom method can also use calcOffsets. Both expressions below
-- produce the supplied byte offset, but one list and one index depend
-- on the caller. The plugin must leave these lookups alone.
newtype Dynamic = Dynamic Word8 deriving (Eq, Show)

instance GStorable Dynamic where
  gsizeOf _ = 1
  galignment _ = 1
  gpeekByteOff p off =
    Dynamic <$> peekByteOff p (calcOffsets [(off, 1), (1, 1)] !! 1)
  gpokeByteOff p off (Dynamic x) =
    let ix = off `mod` 2
    in pokeByteOff p (off - ix + calcOffsets [(1, 1), (1, 1)] !! ix) x

-- Both branches contain a closed lookup. Failure in the first must
-- neither abort compilation under -crash nor prevent folding the second.
{-# NOINLINE guardedSize #-}
guardedSize :: Int
guardedSize = unsafePerformIO $ do
  running <- lookupEnv "DERIVE_STORABLE_PLUGIN_GUARDED"
  if running == Just "1" then fail "valid lookup left at runtime" else return 1

newtype Guarded = Guarded Word8 deriving (Eq, Show)

instance GStorable Guarded where
  gsizeOf _ = 2
  galignment _ = 1
  gpeekByteOff p off =
    let delta | off == 0 = calcOffsets [(1, 1)] !! 3
              | otherwise = calcOffsets [(guardedSize, 1), (1, 1)] !! 1
    in Guarded <$> peekByteOff p (off + delta)
  gpokeByteOff p off (Guarded x) = pokeByteOff p (off + 1) x

main :: IO ()
main = do
  setEnv runtimeMarker "1"
  setEnv "DERIVE_STORABLE_PLUGIN_GUARDED" "1"
  expect 1 (gsizeOf (Late 0))
  expect 1 (galignment (Late 0))
  allocaBytesAligned 8 4 $ \p -> do
    gpokeByteOff p 2 (Guarded 17)
    expect (Guarded 17) =<< gpeekByteOff p 2
    bad <- try (gpeekByteOff p 0) :: IO (Either ErrorCall Guarded)
    case bad of
      Left _ -> return ()
      Right _ -> fail "out-of-range lookup lost its exception"
  allocaBytesAligned 8 4 $ \p -> forM_ [2, 5] $ \off -> do
    pokeByteOff p off (Dynamic 42)
    expect (42 :: Word8) =<< peekByteOff p off
    expect (Dynamic 42) =<< peekByteOff p off
    fillBytes p 0x5a 8
    pokeByteOff p off (Padded 71)
    expect (0x5a :: Word8) =<< peekByteOff p off
    expect (71 :: Word8) =<< peekByteOff p (off + 1)
    expect (Padded 71) =<< peekByteOff p off
    expect (Padded 89) =<< localPadded p off (Padded 89)
    expect (89 :: Word8) =<< peekByteOff p (off + 1)
  allocaBytesAligned 32 4 $ \p -> forM_ [4, 8] $ \off -> do
    let value = Outer 42 (Inner 7 (Field 0x1234abcd) 9) 0xfedcba98
    expect value =<< localRoundTrip p off value
    let wrapped = Wrapped (Identity (Inner 7 (Field 23) 9)) 43
    expect 16 (gsizeOf wrapped)
    expect 4 (galignment wrapped)
    gpokeByteOff p off wrapped
    expect (23 :: Word32) =<< peekByteOff p (off + 4)
    expect (43 :: Word16) =<< peekByteOff p (off + 12)
    expect wrapped =<< gpeekByteOff p off
    expect 20 (sizeOf value)
    expect 4 (alignment value)
    fillBytes p 0x5a 32
    pokeByteOff p off value
    expect (0x5a5a5a5a :: Word32) =<< peekByteOff p (off - 4)
    expect (0x1234abcd :: Word32) =<< peekByteOff p (off + 8)
    expect (0xfedcba98 :: Word32) =<< peekByteOff p (off + 16)
    expect (0x5a5a5a5a :: Word32) =<< peekByteOff p (off + 20)
    expect value =<< peekByteOff p off
#ifdef GSTORABLE_SUMTYPES
    let choices = [A 3, B (Field 0xabcdef01), C 7, D 76, E 42]
    forM_ (zip [0..] choices) $ \(tag, choice) -> do
      pokeByteOff p off choice
      expect (tag :: Word8) =<< peekByteOff p off
      case choice of
        B (Field x) -> expect x =<< peekByteOff p (off + 4)
        _ -> return ()
      expect choice =<< peekByteOff p off
#endif
