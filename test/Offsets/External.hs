{-# LANGUAGE DeriveAnyClass, DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
-- Compile these records without the plugin. The instances in Main
-- must simplify the imported methods themselves.
module External (External(..), ExternalBox(..), ImportedField(..), NestedExternal(..)) where

import Data.Word
import Foreign.Storable.Generic
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

newtype ImportedField = ImportedField Word32 deriving (Eq, Show)

instance Storable ImportedField where
  -- Keep the check in the interface so the compile-time evaluator
  -- does not need to load an object file for this module.
  {-# INLINE sizeOf #-}
  sizeOf _ = unsafePerformIO $ do
    running <- lookupEnv "DERIVE_STORABLE_PLUGIN_STATIC_SIZE"
    if running == Just "1" then fail "imported field layout evaluated at runtime" else return 4
  alignment _ = 4
  peekByteOff p off = ImportedField <$> peekByteOff p off
  pokeByteOff p off (ImportedField x) = pokeByteOff p off x

data External = External ImportedField Word8 deriving (Eq, Show, Generic, GStorable)

newtype ExternalBox = ExternalBox External
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- The imported methods for this record also refer to the layout of External.
data NestedExternal = NestedExternal Word8 External Word16
  deriving (Eq, Show, Generic, GStorable)
