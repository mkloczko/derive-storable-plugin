{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Main where

import Control.Monad (forM_, unless)
import Data.Word
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Storable.Generic (GStorable (..), Storable (..))
import Foreign.Storable.Generic.Tools (calcOffsets)
import Layout
import System.Environment (setEnv)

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

main :: IO ()
main = do
  setEnv runtimeMarker "1"
  allocaBytesAligned 8 4 $ \p -> forM_ [2, 5] $ \off -> do
    pokeByteOff p off (Dynamic 42)
    expect (42 :: Word8) =<< peekByteOff p off
    expect (Dynamic 42) =<< peekByteOff p off
    fillBytes p 0x5a 8
    pokeByteOff p off (Padded 71)
    expect (0x5a :: Word8) =<< peekByteOff p off
    expect (71 :: Word8) =<< peekByteOff p (off + 1)
    expect (Padded 71) =<< peekByteOff p off
  allocaBytesAligned 32 4 $ \p -> forM_ [4, 8] $ \off -> do
    let value = Outer 42 (Inner 7 (Field 0x1234abcd) 9) 0xfedcba98
    expect value =<< localRoundTrip p off value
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
