{-# LANGUAGE CPP, DeriveAnyClass, DeriveGeneric, FlexibleInstances #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, MagicHash #-}
-- Compile these records without the plugin. The instances in Main
-- must simplify the imported methods themselves.
module External
    ( External(..), ExternalBox(..), ImportedField(..), NestedExternal(..)
    , Request(..), Envelope(..), ExternalPair(..), fieldAlignment, importedSlot
#ifdef GSTORABLE_SUMTYPES
    , ExternalSum(..)
#endif
    ) where

import Data.Functor.Identity (Identity)
import Data.Word
import Foreign.Storable.Generic
import GHC.Exts (Int(..), addr2Int#, andI#, uncheckedIShiftRL#)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- GHC can consider the imported Int evaluated even though the
-- interpreter and the executable can compute different values.
{-# INLINABLE importedSlot #-}
importedSlot :: Int
importedSlot = I# (andI# (uncheckedIShiftRL# (addr2Int# "imported slot"#) 10#) 127#)

newtype ImportedField = ImportedField Word32 deriving (Eq, Show)

instance Storable ImportedField where
  -- Keep the check in the interface so the compile-time evaluator
  -- does not need to load an object file for this module.
  {-# INLINE sizeOf #-}
  sizeOf _ = unsafePerformIO $ do
    running <- lookupEnv "DERIVE_STORABLE_PLUGIN_STATIC_SIZE"
    if running == Just "1" then fail "imported field layout evaluated at runtime" else return 4
  {-# INLINE alignment #-}
  alignment _ = 4
  peekByteOff p off = ImportedField <$> peekByteOff p off
  pokeByteOff p off (ImportedField x) = pokeByteOff p off x

data External = External ImportedField Word8 deriving (Eq, Show, Generic, GStorable)

#ifdef GSTORABLE_SUMTYPES
data ExternalSum = Small Word8 | Large Word32 Word8 deriving (Eq, Show, Generic, GStorable)
#endif

-- GHC can rename the exported INLINE method to this alias.
fieldAlignment :: External -> Int
fieldAlignment = alignment

newtype ExternalBox = ExternalBox External
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- The imported methods for this record also refer to the layout of External.
data NestedExternal = NestedExternal Word8 External Word16
  deriving (Eq, Show, Generic, GStorable)

-- GHC can disambiguate repeated layout method names with a suffix.
data Request = Request NestedExternal Word32 deriving (Eq, Show, Generic, GStorable)
data Envelope = Envelope Word32 Request deriving (Eq, Show, Generic, GStorable)

-- A specialised method can refer directly to ImportedField's sizeOf.
data ExternalPair a = ExternalPair a Word8 deriving (Eq, Show, Generic)
instance Storable a => GStorable (ExternalPair a) where
  {-# SPECIALIZE instance GStorable (ExternalPair ImportedField) #-}
  {-# SPECIALIZE instance GStorable (ExternalPair (Identity ImportedField)) #-}
  {-# SPECIALIZE instance GStorable (ExternalPair ExternalBox) #-}
  {-# SPECIALIZE instance GStorable (ExternalPair Word16) #-}
