{-# LANGUAGE DeriveGeneric, FlexibleInstances #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Specialised (Layer(..)) where

import Data.Word
import External
import Foreign.Storable.Generic
import GHC.Generics (Generic)

-- An importing caller must be able to use both outer specialisations.
-- The inner dictionary has its own rule in the same Rec group or in
-- a separately compiled module.
data Layer a = Layer ImportedField a deriving (Eq, Show, Generic)

instance Storable a => GStorable (Layer a) where
  {-# SPECIALIZE instance GStorable (Layer Word16) #-}
  {-# SPECIALIZE instance GStorable (Layer (Layer Word16)) #-}
  {-# SPECIALIZE instance GStorable (Layer (ExternalPair Word16)) #-}
