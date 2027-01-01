{-# LANGUAGE DeriveGeneric, FlexibleInstances #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Specialised (Layer(..), FieldInfo(..)) where

import Data.Word
import External
import Foreign.Storable.Generic (GStorable, Storable)
import GHC.Generics (Generic)

-- An importing caller must be able to use both outer specialisations.
-- The inner dictionary has its own rule in the same Rec group or in
-- a separately compiled module.
data Layer a = Layer ImportedField a deriving (Eq, Show, Generic)

instance Storable a => GStorable (Layer a) where
  {-# SPECIALIZE instance GStorable (Layer Word16) #-}
  {-# SPECIALIZE instance GStorable (Layer (Layer Word16)) #-}
  {-# SPECIALIZE instance GStorable (Layer (ExternalPair Word16)) #-}

-- ImportedField only has a Storable instance. This unrelated method
-- must not create an empty dependency layer ahead of every Layer.
class FieldInfo a where
  galignment :: a -> Int

instance FieldInfo ImportedField where
  galignment _ = 1
