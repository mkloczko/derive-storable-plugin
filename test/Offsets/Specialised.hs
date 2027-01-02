{-# LANGUAGE DataKinds, KindSignatures, ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric, FlexibleInstances #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Specialised (Layer(..), Chunk(..), FieldInfo(..)) where

import Data.Proxy (Proxy(..))
import Data.Word
import External
import Foreign.Storable.Generic (GStorable, Storable(..))
import GHC.Generics (Generic)
import GHC.TypeLits (KnownNat, Nat, natVal)

-- An importing caller must be able to use both outer specialisations.
-- The inner dictionary has its own rule in the same Rec group or in
-- a separately compiled module.
data Layer a = Layer ImportedField a deriving (Eq, Show, Generic)

instance Storable a => GStorable (Layer a) where
  {-# SPECIALIZE instance GStorable (Layer Word16) #-}
  {-# SPECIALIZE instance GStorable (Layer (Layer Word16)) #-}
  {-# SPECIALIZE instance GStorable (Layer (ExternalPair Word16)) #-}
  {-# SPECIALIZE instance GStorable (Layer (Chunk 3)) #-}
  {-# SPECIALIZE instance GStorable (Layer (Chunk 4)) #-}

-- The caller and the specialisation can get distinct KnownNat
-- dictionaries for the same amount of padding on GHC 9.14.
newtype Chunk (n :: Nat) = Chunk Word8 deriving (Eq, Show)

instance KnownNat n => Storable (Chunk n) where
  {-# INLINE sizeOf #-}
  sizeOf _ = 1 + fromIntegral (natVal (Proxy :: Proxy n))
  {-# INLINE alignment #-}
  alignment _ = 1
  peekByteOff p off = Chunk <$> peekByteOff p off
  pokeByteOff p off (Chunk x) = pokeByteOff p off x

-- ImportedField only has a Storable instance. This unrelated method
-- must not create an empty dependency layer ahead of every Layer.
class FieldInfo a where
  galignment :: a -> Int

instance FieldInfo ImportedField where
  galignment _ = 1
