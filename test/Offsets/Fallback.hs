{-# OPTIONS_GHC -dcore-lint -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-v0 #-}
module Fallback (Late(..)) where

import Data.Word (Word8)
import Foreign.Storable.Generic
import Layout (runtimeMarker)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- Deliberately fail both compile-time evaluations. Core Lint catches
-- replacing a method (Late -> Int) with just its body (Int). Without
-- -crash the original methods must still work when the program runs.
{-# NOINLINE unavailable #-}
unavailable :: Int -> Int
unavailable n = unsafePerformIO $ do
  running <- lookupEnv runtimeMarker
  if running == Just "1" then return n else fail "layout unavailable during compilation"

newtype Late = Late Word8

instance GStorable Late where
  {-# INLINE gsizeOf #-}
  gsizeOf _ = unavailable 1
  {-# INLINE galignment #-}
  galignment _ = unavailable 1
  gpeekByteOff p off = Late <$> peekByteOff p off
  gpokeByteOff p off (Late x) = pokeByteOff p off x
