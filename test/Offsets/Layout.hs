{-# LANGUAGE CPP, DeriveAnyClass, DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Layout where

import Control.Monad (when)
import Data.Functor.Identity (Identity(..))
import Data.Word
import Foreign.Ptr (Ptr)
import Foreign.Storable.Generic
import qualified Foreign.Storable.Generic as G
import Foreign.Storable.Generic.Tools (calcOffsets)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- A round trip alone also passes when offsets are computed at runtime.
-- Give the field an ordinary layout during compilation and detect any
-- attempt to evaluate that layout in the test process. This checks both
-- the generated methods and their unfoldings in the importing module.
runtimeMarker :: String
runtimeMarker = "DERIVE_STORABLE_PLUGIN_OFFSETS_TEST_RUNNING"

{-# NOINLINE staticLayout #-}
staticLayout :: Int -> Int
staticLayout n = unsafePerformIO $ do
  running <- lookupEnv runtimeMarker
  when (running == Just "1") (fail "field layout evaluated at runtime")
  return n

newtype Field = Field Word32 deriving (Eq, Show)

instance Storable Field where
  sizeOf _ = staticLayout (sizeOf (0 :: Word32))
  alignment _ = staticLayout (alignment (0 :: Word32))
  peekByteOff p off = Field <$> peekByteOff p off
  pokeByteOff p off (Field x) = pokeByteOff p off x

-- A handwritten instance can keep a boxed (!!) call even when the
-- derived methods in the same module have inlined the indexing loop.
newtype Padded = Padded Word8 deriving (Eq, Show)

instance GStorable Padded where
  gsizeOf _ = 2
  galignment _ = 1
  gpeekByteOff p off =
    Padded <$> peekByteOff p (off + paddedOffset)
  -- This method also depends on the size method of its own instance.
  gpokeByteOff p off (Padded x) =
    let padding = gsizeOf (Padded 0) - 1
    in pokeByteOff p (off + calcOffsets [(staticLayout padding, 1), (1, 1)] !! 1) x

-- Sharing a layout constant with an ordinary function that takes a
-- list and an Int must not turn it into a dynamic list index.
paddedOffset :: Int
paddedOffset = calcOffsets [(staticLayout 1, 1), (1, 1)] !! 1

addFirst :: [Int] -> Int -> Int
addFirst [] _ = 0
addFirst (x:_) n = x + n

paddedStart :: [Int] -> Int
paddedStart xs = addFirst xs paddedOffset

-- This method has the same occurrence name as a GStorable method.
-- Its result depends on the value and must remain a runtime call.
class Other a where
  galignment :: a -> Int

instance Other Padded where
  galignment (Padded x) = fromIntegral x

data Inner = Inner Word8 Field Word16 deriving (Eq, Show, Generic, GStorable)
data Outer = Outer Word16 Inner Word32 deriving (Eq, Show, Generic, GStorable)

-- Four fields make GHC 8.2 and 8.4 combine several field counts in
-- the worker for each method. The first field detects a missed fold.
data Four = Four Field Word16 Word32 Word8 deriving (Eq, Show, Generic, GStorable)

-- GHC can replace a method binder with an exported alias of the same
-- type. Keep all four aliases free of arguments to exercise that path.
fourSize, fourAlignment :: Four -> Int
fourSize = sizeOf
fourAlignment = alignment

readFour :: Ptr a -> Int -> IO Four
readFour = peekByteOff

writeFour :: Ptr a -> Int -> Four -> IO ()
writeFour = pokeByteOff

-- Sixteen fields give older GHCs nested unboxings of field counts.
data Wide = Wide Field Field Field Field Field Field Field Field
                 Field Field Field Field Field Field Field Field
  deriving (Eq, Show, Generic, GStorable)

-- The dependency on Inner is hidden below a Storable wrapper.
data Wrapped = Wrapped (Identity Inner) Word16 deriving (Eq, Show, Generic, GStorable)

-- GHC casts Inner's methods to the newtype. The final Field also
-- detects runtime layout work in the enclosing record itself.
newtype NewInner = NewInner Inner
  deriving stock (Eq, Show)
  deriving newtype GStorable

data WithNewtype = WithNewtype Word8 NewInner Field
  deriving (Eq, Show, Generic, GStorable)

#ifdef GSTORABLE_SUMTYPES
-- Both branches index a single byte. The constructor count is still
-- constant when the two field counts simplify to the same value.
data Twin = FirstByte Word8 | SecondByte Word8
  deriving (Eq, Show, Generic, GStorable)

-- Exercise both sides of the nested generic sum, including subtree counts.
data Choice = A Word16 | B Field | C Word8 | D Word16 | E Word8
  deriving (Eq, Show, Generic, GStorable)
#endif

-- Compile a caller in the instance module too. The first simplifier
-- must not inline generic method bodies here before substitution.
{-# NOINLINE localRoundTrip #-}
localRoundTrip :: Ptr a -> Int -> Outer -> IO Outer
localRoundTrip p off value = do
  when (gsizeOf value /= 20 || G.galignment value /= 4) (fail "local layout")
  gpokeByteOff p off value
  gpeekByteOff p off

-- Padded has no INLINE pragma. Its callers need the same protection
-- against premature inlining as the derived defaults.
{-# NOINLINE localPadded #-}
localPadded :: Ptr a -> Int -> Padded -> IO Padded
localPadded p off value = do
  gpokeByteOff p off value
  gpeekByteOff p off
