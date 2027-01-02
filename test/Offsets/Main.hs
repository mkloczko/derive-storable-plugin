{-# LANGUAGE CPP, DeriveGeneric, FlexibleInstances #-}
{-# LANGUAGE DataKinds, KindSignatures #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-crash #-}
module Main where

import AddressIndex (Addressed(..), firstSlot, secondSlot)
import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_, unless)
#ifdef GSTORABLE_SUMTYPES
import Counts (LastByte(..), LastOfPairs(..))
#endif
import Data.Functor.Identity (Identity(..))
import Data.IORef
import Data.Word
import External
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable.Generic (GStorable (..), Storable (..))
import Foreign.Storable.Generic.Tools (calcAlignment, calcOffsets)
import Foreign.Storable.Generic.Tools.TypeFuns (sumArity)
import Fallback (Late(..))
import GHC.Exts (inline)
import GHC.Generics (Generic, Rep)
import GHC.TypeLits (Nat)
import Layout hiding (galignment)
import qualified Layout
import Specialised (Chunk(..), Layer(..))
import System.Environment (lookupEnv, setEnv)
import System.IO.Unsafe (unsafePerformIO)

-- GHC 9.6.7 can exhaust its simplifier budget specialising this
-- assertion under -prof -fprof-auto-exported, even without the plugin.
{-# NOINLINE expect #-}
expect :: (Eq a, Show a) => a -> a -> IO ()
expect want got = unless (want == got) (fail ("expected " ++ show want ++ ", got " ++ show got))

-- GHC can cast an imported method reference instead of a lambda.
newtype Imported = Imported External
  deriving stock (Eq, Show)
  deriving newtype GStorable

newtype ImportedSpecial = ImportedSpecial (ExternalPair ImportedField)
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- When all lookups float out of the specialised body, its INLINE
-- unfolding must also use the folded offsets.
newtype ImportedIdentity = ImportedIdentity (ExternalPair (Identity ImportedField))
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- An imported specialisation can inline a field method which has
-- its own offset loop.
newtype ImportedBox = ImportedBox (ExternalPair ExternalBox)
  deriving stock (Eq, Show)
  deriving newtype GStorable

newtype ImportedNested = ImportedNested Envelope
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- Layout is also compiled with the plugin. GHC can export the methods
-- of its newtype as constant functions without an INLINE pragma.
newtype ImportedInner = ImportedInner NewInner
  deriving stock (Eq, Show)
  deriving newtype GStorable

-- Under -fhpc the direct field can refer to a generated alias of a
-- constant (NewInner) or an INLINE method (ExternalBox below).
data Chain = Chain ImportedInner NewInner deriving (Eq, Show, Generic)
instance GStorable Chain

data WithImported = WithImported Word8 Imported Word8 deriving (Eq, Show, Generic)
instance GStorable WithImported

-- A local generic method can refer to the same nested layout directly.
data WithExternal = WithExternal NestedExternal ExternalBox deriving (Eq, Show, Generic)
instance GStorable WithExternal

#ifdef GSTORABLE_SUMTYPES
data WithSum = WithSum ImportedField ExternalSum Word32 deriving (Eq, Show, Generic)
instance GStorable WithSum
#endif

-- Specialising a polymorphic caller in this module can put Imported's
-- methods in a recursive group on GHC 9.4 and earlier.
checkRoundTrip :: (Eq a, Show a, Storable a) => Ptr b -> Int -> (Int, Int) -> a -> IO ()
checkRoundTrip p off layout x = do
  expect layout (sizeOf x, alignment x)
  pokeByteOff p off x
  expect x =<< peekByteOff p off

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

{-# NOINLINE staticSize #-}
staticSize :: Int
staticSize = unsafePerformIO $ do
  running <- lookupEnv "DERIVE_STORABLE_PLUGIN_STATIC_SIZE"
  if running == Just "1" then fail "valid lookup left at runtime" else return 1

-- Detect premature evaluation without making a failing test hang. An
-- opaque call can diverge even when it has no free variables.
{-# NOINLINE runtimeIndex #-}
runtimeIndex :: Int -> Int
runtimeIndex i = unsafePerformIO $ do
  running <- lookupEnv "DERIVE_STORABLE_PLUGIN_STATIC_SIZE"
  return (if running == Just "1" then i else 0)

-- Choose a count distinct from the other KnownNat dictionaries here so
-- GHC 8.2 and 8.4 inline the conversion instead of sharing the count.
data Day = Mon | Tue | Wed | Thu | Fri | Sat | Sun deriving Generic

-- The opaque operand can end up inside that conversion. The correct
-- index is one. Evaluating it too early would select byte seven.
{-# NOINLINE guardedCount #-}
guardedCount :: Int
guardedCount = sumArity (undefined :: Rep Day ()) - runtimeIndex 6

-- This traversal uses the head, tail and index just like (!!), but
-- computes a new value when it reaches the selected element.
{-# NOINLINE customWalk #-}
customWalk :: [Int] -> Int -> Int
customWalk [] _ = 0
customWalk (x:xs) i
  | i == 0 = runtimeIndex x
  | otherwise = customWalk xs (i - 1)

-- A top-level loop can index a list without calling (!!) at all.
{-# NOINLINE topLoop #-}
topLoop :: [Int] -> Int -> Int
topLoop [] _ = 0
topLoop (x:xs) i
  | i == 0 = x
  | otherwise = topLoop xs (i - 1)

-- An inlined lookup in the fallback still belongs to this traversal.
{-# NOINLINE fallbackWalk #-}
fallbackWalk :: [Int] -> Int -> Int
fallbackWalk [] i = inline (!!) [runtimeIndex 1] i
fallbackWalk (x:xs) i
  | i == 0 = x
  | otherwise = fallbackWalk xs (i - 1)

-- GHC can leave a selector partially applied, with the list supplied
-- but the index still missing.
{-# NOINLINE validDelta #-}
validDelta :: Int -> Int
validDelta = ([calcOffsets [(staticSize, 1), (1, 1)] !! 1] !!)

-- The simplifier can eta-expand a named partial selector.
{-# NOINLINE chooseDelta #-}
chooseDelta :: Int -> Int
chooseDelta = (calcOffsets [(1, 1), (1, 1)] !!)

-- The indexing function and its argument may each be shared.
{-# NOINLINE selectFrom #-}
selectFrom :: [Int] -> Int -> Int
selectFrom xs = inline (!!) xs

-- A second helper can pass the index on to a shared selector.
{-# NOINLINE nextDelta #-}
nextDelta :: Int -> Int
nextDelta i = selectFrom [0, 0, 1] (i + 1)

{-# NOINLINE combineOffsets #-}
combineOffsets :: (Int -> Int) -> Int -> Int
combineOffsets get i = get i + 2 * get (1 - i)

-- The comparison can float to a Bool binding while the index is
-- shared by another branch. Each table lookup first unboxes the tag.
sharedIndex :: Int
sharedIndex = calcOffsets [(runtimeIndex 1, 1), (9, 1)] !! 1

{-# NOINLINE guardedIndex #-}
guardedIndex :: Word8 -> Int
guardedIndex tag
  | sharedIndex == 1 = [0, 1, 0, 1] !! i
  | otherwise = [0, 1, 0, 1] !! (3 - i)
  where i = fromIntegral (tag `mod` 4)

-- A failed lookup and opaque indices must stay in their own branches
-- without preventing the last, static lookup from folding.
newtype Guarded = Guarded Word8 deriving (Eq, Show)

instance GStorable Guarded where
  gsizeOf _ = 2
  galignment _ = 1
  -- An IO result can still be a computed index, unlike a tag read
  -- directly from memory. Its computation must remain in the program.
  gpeekByteOff p 22 = do
    ix <- evaluate (calcOffsets [(runtimeIndex 1, 1), (13, 1)] !! 1)
    Guarded <$> peekByteOff p (22 + ([0, 1] !! ix))
  gpeekByteOff p off =
    let offsets = calcOffsets [(1, 1), (1, 1)]
        delta | off == 0 = calcOffsets [(1, 1)] !! 3
              | off == 1 = offsets !! runtimeIndex 1
              | off == 2 = calcOffsets [(1, 1), (1, 1), (1, 1)] !! calcAlignment [runtimeIndex 2] - 1
              | off == 3 = offsets !! (calcOffsets [(runtimeIndex 1, 1), (1, 1)] !! 1)
              | off == 4 = customWalk offsets 1
              | off == 5 = fallbackWalk offsets 2
              | off == 6 = chooseDelta (calcAlignment [runtimeIndex 2] - 1)
              | off == 7 = offsets !! (if calcAlignment [runtimeIndex 2] == 2 then 1 else 0)
              -- Inlining (!!) can float its index and the negative
              -- check into two separate helpers.
              | off == 8 = inline (!!) (calcOffsets [(1, 1), (off, 1)])
                             (calcOffsets [(runtimeIndex 1, 1), (2, 1)] !! 1)
              -- Under -fhpc the section can hide beneath counting ticks.
              | off == 9 = let get = (offsets !!)
                               ix = calcOffsets [(runtimeIndex 1, 1), (3, 1)] !! 1
                           in get ix + 2 * get (1 - ix)
              -- The comparison and lookup can unbox a shared index
              -- in separate bindings.
              | off == 10 = let ix = calcOffsets [(runtimeIndex 1, 1), (4, 1)] !! 1
                            in if ix < 0 then 0 else inline (!!) dynamic ix
              | off == 11 = combineOffsets (selectFrom dynamic)
                  (calcOffsets [(runtimeIndex 1, 1), (5, 1)] !! 1)
              -- Case-of-case can move the lookup into both branches.
              | off == 12 = let ix = calcOffsets [(runtimeIndex 1, 1), (6, 1)] !! 1
                            in dynamic !! (if ix == 0 then 0 else 1)
              -- Both alternatives start at index zero but the result
              -- feeds a second lookup, sometimes through a sign check.
              | off == 13 = let ix = calcOffsets [(runtimeIndex 1, 1), (7, 1)] !! 1
                            in dynamic !! (if ix == 0 then other !! 0 else dynamic !! 0 + 1)
              | off == 14 = let ix = calcOffsets [(runtimeIndex 1, 1), (8, 1)] !! 1
                            in inline (!!) dynamic (if ix == 0 then other !! 0 else dynamic !! 0 + 1)
              | off == 15 = guardedIndex (fromIntegral off)
              | off == 16 = sharedIndex
              | off == 17 = calcOffsets (replicate 8 (1, 1)) !! guardedCount
              -- The other branch can be a literal or the negative-index
              -- error after GHC inlines the lookup.
              | off == 18 = let ix = calcOffsets [(runtimeIndex 1, 1), (10, 1)] !! 1
                            in if ix == 0 then 0 else dynamic !! 1
              | off == 19 = let ix = calcOffsets [(runtimeIndex 1, 1), (11, 1)] !! 1
                            in inline (!!) dynamic (if ix == 0 then -1 else 1)
              | off == 20 = nextDelta (calcOffsets [(runtimeIndex 1, 1), (12, 1)] !! 1)
              | off == 23 = topLoop dynamic (calcOffsets [(runtimeIndex 1, 1), (14, 1)] !! 1)
              | otherwise = validDelta (off - 21)
        other = calcOffsets [(off, 1), (3, 1)]
        dynamic = calcOffsets [(1, 1), (off, 1)]
        -- The byte offset follows the index and the pointer.
        readers = [\_ _ -> return (Guarded 0), \q i -> Guarded <$> peekByteOff q i]
        tag = calcAlignment [runtimeIndex 2] - 1
    in (readers !! tag) p (off + delta)
  gpokeByteOff p off (Guarded x) = pokeByteOff p (off + 1) x

-- A dynamic tag selects two static offsets and one dynamic offset.
data Selected = Selected Word8 Word8 Word8 deriving (Eq, Show)

-- This is a separate recursive top-level worker on older GHCs.
selectedOffset :: Word8 -> Int
selectedOffset 0 = calcOffsets [(staticSize, 1), (1, 1), (1, 1)] !! 2
selectedOffset tag = 2 + selectedOffset (tag - 1)

smallOffset :: Int
smallOffset = calcOffsets [(staticSize + 1, 1), (1, 1)] !! 1

-- This caller uses the same constant to choose between two lookups.
-- It is outside the call graph of the instance.
selectedEnd :: [Int] -> Int
selectedEnd xs = if smallOffset == 2 then xs !! 0 else xs !! 1

data FieldTag = FieldTag Word8

{-# NOINLINE decodeTag #-}
decodeTag :: Word8 -> FieldTag
decodeTag tag = FieldTag (tag `mod` 3)

instance GStorable Selected where
  gsizeOf _ = 7
  galignment _ = 1
  gpeekByteOff p off = do
    -- This static read precedes a runtime tag used as an index.
    x <- peekByteOff p (off + calcOffsets [(staticSize, 1), (1, 1)] !! 1)
    tag <- peekByteOff p off
    let wide = calcOffsets [(staticSize + 3, 1), (1, 1)] !! 1
        -- Keep the index inside a list element lazy too.
        ix = calcAlignment [runtimeIndex 2] - fromIntegral tag
        other = reverse (calcOffsets [(2, 1), (2, 1), (2, 1), (1, 1)]) !! ix
        -- Choosing the list leaves the index unchanged. The shared
        -- offset used in the test must still fold.
        fields = [other, wide, smallOffset]
        -- The two copies of the inner table can float separately.
        field | wide == 4 = reverse fields !! ([0, 1, 2] !! fromIntegral tag)
              | otherwise = fields !! ([0, 1, 2] !! fromIntegral tag)
    Selected x tag <$> peekByteOff p (off + field)
  gpokeByteOff _ _ (Selected _ tag _) | tag > 2 = fail "invalid tag"
  gpokeByteOff p off (Selected first tag x) = do
    pokeByteOff p (off + 1) first
    pokeByteOff p off tag
    -- Decoding the tag changes only the list. GHC can also float
    -- out two different bindings for the same zero.
    let field | smallOffset == 2 = case decodeTag tag of
                  FieldTag k -> [selectedOffset k, 1] !! 0
              | otherwise = [1, selectedOffset tag] !! 0
    pokeByteOff p (off + field) x

-- A polymorphic dictionary and its concrete specialisation coexist.
-- The static layout must disappear from the specialised methods.
newtype Byte = Byte Word8 deriving (Eq, Show)

instance Storable Byte where
  sizeOf _ = staticSize
  alignment _ = 1
  peekByteOff p off = Byte <$> peekByteOff p off
  pokeByteOff p off (Byte x) = pokeByteOff p off x

-- Evaluating a layout can require a local definition. Copying arbitrary
-- dependencies into the installed reads and writes can duplicate a CAF.
{-# NOINLINE accesses #-}
accesses :: IORef Int
accesses = unsafePerformIO (newIORef 0)

newtype Counted = Counted Word8 deriving (Eq, Show)

instance Storable Counted where
  sizeOf _ = 1
  alignment _ = 1
  peekByteOff p off = do
    modifyIORef' accesses (+1)
    Counted <$> peekByteOff p off
  pokeByteOff p off (Counted x) = do
    modifyIORef' accesses (+1)
    pokeByteOff p off x

-- A field can implement a nonzero offset by rebasing its pointer.
-- Its recursive methods must be in scope while optimising Tracked.
newtype Rebased = Rebased Word8 deriving (Eq, Show)

instance GStorable Rebased where
  gsizeOf _ = 1
  galignment _ = 1
  gpeekByteOff p 0 = Rebased <$> peekByteOff p 0
  gpeekByteOff p off = gpeekByteOff (p `plusPtr` off) 0
  gpokeByteOff p 0 (Rebased x) = pokeByteOff p 0 x
  gpokeByteOff p off x = gpokeByteOff (p `plusPtr` off) 0 x

-- These methods have no enclosing record to trigger a visit.
newtype Standalone = Standalone Word8 deriving (Eq, Show)

instance GStorable Standalone where
  {-# INLINABLE gsizeOf #-}
  gsizeOf _ = staticSize + 1
  {-# INLINABLE galignment #-}
  galignment _ = staticSize
  gpeekByteOff p 0 = Standalone <$> peekByteOff p (calcOffsets [(staticSize, 1), (1, 1)] !! 1)
  gpeekByteOff p off = gpeekByteOff (p `plusPtr` off) 0
  gpokeByteOff p 0 (Standalone x) = pokeByteOff p (calcOffsets [(staticSize, 1), (1, 1)] !! 1) x
  gpokeByteOff p off x = gpokeByteOff (p `plusPtr` off) 0 x

data Tracked = Tracked Byte Counted Rebased deriving (Eq, Show, Generic)
instance GStorable Tracked

data Pair a = Pair a Word8 deriving (Eq, Show, Generic)

instance Storable a => GStorable (Pair a) where
  {-# SPECIALIZE instance GStorable (Pair Byte) #-}
  {-# SPECIALIZE instance GStorable (Pair (Identity (Identity Byte))) #-}

-- The outer specialisation needs to match even when GHC has
-- specialised the inner dictionary first.
data Box a = Box a Byte deriving (Eq, Show, Generic)

instance Storable a => GStorable (Box a) where
  {-# SPECIALIZE instance GStorable (Box (Pair Byte)) #-}

-- Concrete dictionary arguments can include literals and function types.
data Packet (v :: Nat) callback = Packet Word8 Byte deriving (Eq, Show, Generic)
instance GStorable (Packet 1 (Word8 -> IO ()))

type IdentityPair = Pair (Identity (Identity Byte))

-- A type annotation on the right makes GHC 9.14 construct a local
-- dictionary with a different name from the one in the SPECIALIZE rule.
checkIdentity = checkRoundTrip :: Ptr IdentityPair -> Int -> (Int, Int) -> IdentityPair -> IO ()

checkSmall :: IO ()
checkSmall =
  allocaBytesAligned 8 4 $ \p -> do
    forM_ [Selected 11 0 51, Selected 13 1 73, Selected 17 2 98] $ \x -> do
      fillBytes p 0x5a 8
      gpokeByteOff p 1 x
      expect x =<< gpeekByteOff p 1
    checkRoundTrip p 2 (2, 1) (Standalone 38)
    expect (38 :: Word8) =<< peekByteOff p 3
    let tracked = Tracked (Byte 70) (Counted 51) (Rebased 97)
    gpokeByteOff p 2 tracked
    expect (51 :: Word8) =<< peekByteOff p 3
    expect (97 :: Word8) =<< peekByteOff p 4
    expect 1 =<< readIORef accesses
    expect tracked =<< gpeekByteOff p 2
    expect 2 =<< readIORef accesses

checkPairs :: IO ()
checkPairs =
  allocaBytesAligned 8 4 $ \p -> do
    let pair = Pair (Byte 1) 2
    expect 2 (gsizeOf pair)
    expect 1 (galignment pair)
    gpokeByteOff p 2 pair
    expect (2 :: Word8) =<< peekByteOff p 3
    expect pair =<< gpeekByteOff p 2
    checkIdentity p 4 (2, 1) (Pair (Identity (Identity (Byte 17))) 51)
    expect (51 :: Word8) =<< peekByteOff p 5
    checkRoundTrip p 2 (3, 1) (Box (Pair (Byte 1) 2) (Byte 3))
    expect ([1, 2, 3] :: [Word8]) =<< mapM (peekByteOff p) [2, 3, 4]
    -- A different type still uses the general instance.
    let other = Pair (0x1234 :: Word16) 90
    expect 4 (gsizeOf other)
    expect 2 (galignment other)
    gpokeByteOff p 2 other
    expect (90 :: Word8) =<< peekByteOff p 4
    expect other =<< gpeekByteOff p 2

-- Each range contains distinct bytes. A baked-in interpreter address
-- can select the wrong byte even if a round trip happens to succeed.
checkAddresses :: IO ()
checkAddresses = allocaBytesAligned 392 4 $ \p -> do
  forM_ [0..387] $ \i -> pokeByteOff p (i + 2) (fromIntegral i :: Word8)
  let value = Addressed (fromIntegral firstSlot)
                        (fromIntegral (132 + secondSlot))
                        (fromIntegral (260 + importedSlot))
  expect value =<< gpeekByteOff p 2
  gpokeByteOff p 2 (Addressed 43 57 81)
  expect (43 :: Word8) =<< peekByteOff p (2 + firstSlot)
  expect (57 :: Word8) =<< peekByteOff p (2 + 132 + secondSlot)
  expect (81 :: Word8) =<< peekByteOff p (2 + 260 + importedSlot)

checkIndices :: IO ()
checkIndices = do
  expect 0 (paddedStart [])
  expect 4 (paddedStart [3])
  expect 3 (selectedEnd [3, 5])
  allocaBytesAligned 28 4 $ \p -> do
    forM_ [1..23] $ \off -> do
      fillBytes p 0x5a 28
      let value = Guarded (fromIntegral off)
      gpokeByteOff p off value
      expect value =<< gpeekByteOff p off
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
    expect 71 (Layout.galignment (Padded 71))
    expect (Padded 89) =<< localPadded p off (Padded 89)
    expect (89 :: Word8) =<< peekByteOff p (off + 1)

checkWide :: IO ()
checkWide =
  allocaBytesAligned 72 4 $ \p -> do
    let wide = Wide (Field 1) (Field 2) (Field 3) (Field 4)
                    (Field 5) (Field 6) (Field 7) (Field 8)
                    (Field 9) (Field 10) (Field 11) (Field 12)
                    (Field 13) (Field 14) (Field 15) (Field 16)
    checkRoundTrip p 4 (64, 4) wide
    forM_ [1..16] $ \i -> expect (fromIntegral i :: Word32) =<< peekByteOff p (4 * i)

checkProducts :: IO ()
checkProducts =
  allocaBytesAligned 32 4 $ \p -> forM_ [4, 8] $ \off -> do
    let packet = Packet 37 (Byte 41) :: Packet 1 (Word8 -> IO ())
    checkRoundTrip p off (2, 1) packet
    expect (41 :: Word8) =<< peekByteOff p (off + 1)

    let four = Four (Field 23) 0x4321 0x1234abcd 75
    checkRoundTrip p off (16, 4) four
    expect (16, 4) (fourSize four, fourAlignment four)
    fillBytes p 0x5a 32
    writeFour p off four
    expect four =<< readFour p off
    expect (23 :: Word32) =<< peekByteOff p off
    expect (0x4321 :: Word16) =<< peekByteOff p (off + 4)
    expect (0x1234abcd :: Word32) =<< peekByteOff p (off + 8)
    expect (75 :: Word8) =<< peekByteOff p (off + 12)

checkLocal :: IO ()
checkLocal =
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

    let inner = NewInner (Inner 7 (Field 23) 9)
        record = WithNewtype 42 inner (Field 0xfedcba98)
    expect 12 (gsizeOf inner)
    expect 4 (galignment inner)
    expect 20 (sizeOf record)
    expect 4 (alignment record)
    fillBytes p 0x5a 32
    pokeByteOff p off record
    expect (42 :: Word8) =<< peekByteOff p off
    expect (7 :: Word8) =<< peekByteOff p (off + 4)
    expect (23 :: Word32) =<< peekByteOff p (off + 8)
    expect (9 :: Word16) =<< peekByteOff p (off + 12)
    expect (0xfedcba98 :: Word32) =<< peekByteOff p (off + 16)
    expect record =<< peekByteOff p off

    fillBytes p 0x5a 32
    let second = NewInner (Inner 3 (Field 37) 0x6789)
    checkRoundTrip p off (24, 4) (Chain (ImportedInner inner) second)
    expect (23 :: Word32) =<< peekByteOff p (off + 4)
    expect (37 :: Word32) =<< peekByteOff p (off + 16)
    expect (0x6789 :: Word16) =<< peekByteOff p (off + 20)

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
    forM_ (zip [0..] [FirstByte 23, SecondByte 53]) $ \(tag, twin) -> do
      pokeByteOff p off twin
      expect (tag :: Word8) =<< peekByteOff p off
      expect twin =<< peekByteOff p off
    fillBytes p 0x5a 32
    checkRoundTrip p off (2, 1) (LastByte 77)
    expect (0x5a :: Word8) =<< peekByteOff p off
    expect (77 :: Word8) =<< peekByteOff p (off + 1)
    expect (0x5a :: Word8) =<< peekByteOff p (off + 2)
    fillBytes p 0x5a 32
    checkRoundTrip p off (6, 1) (LastOfPairs 63)
    forM_ [0, 1, 2, 3, 4, 6] $ \i -> expect (0x5a :: Word8) =<< peekByteOff p (off + i)
    expect (63 :: Word8) =<< peekByteOff p (off + 5)
    let choices = [A 3, B (Field 0xabcdef01), C 7, D 76, E 42]
    forM_ (zip [0..] choices) $ \(tag, choice) -> do
      pokeByteOff p off choice
      expect (tag :: Word8) =<< peekByteOff p off
      case choice of
        B (Field x) -> expect x =<< peekByteOff p (off + 4)
        _ -> return ()
      expect choice =<< peekByteOff p off
#endif

checkLayers :: IO ()
checkLayers =
  allocaBytesAligned 24 4 $ \p -> forM_ [4, 8] $ \off -> do
    let inner = Layer (ImportedField 7) (43 :: Word16)
    checkRoundTrip p off (12, 4) (Layer (ImportedField 31) inner)
    expect (31 :: Word32) =<< peekByteOff p off
    expect (7 :: Word32) =<< peekByteOff p (off + 4)
    expect (43 :: Word16) =<< peekByteOff p (off + 8)
    let pair = ExternalPair (21 :: Word16) 27
    checkRoundTrip p off (8, 4) (Layer (ImportedField 9) pair)
    expect (9 :: Word32) =<< peekByteOff p off
    expect (21 :: Word16) =<< peekByteOff p (off + 4)
    expect (27 :: Word8) =<< peekByteOff p (off + 6)
    checkRoundTrip p off (8, 4) (Layer (ImportedField 71) (Chunk 11 :: Chunk 3))
    expect (11 :: Word8) =<< peekByteOff p (off + 4)
    checkRoundTrip p off (12, 4) (Layer (ImportedField 72) (Chunk 12 :: Chunk 4))
    expect (12 :: Word8) =<< peekByteOff p (off + 4)

checkImports :: IO ()
checkImports =
  allocaBytesAligned 32 4 $ \p -> forM_ [4, 8] $ \off -> do
    let external = External (ImportedField 0x1234) 6
        imported = Imported external
    expect 4 (fieldAlignment external)
    expect 8 (gsizeOf imported)
    expect 4 (galignment imported)
    gpokeByteOff p off imported
    expect (0x1234 :: Word32) =<< peekByteOff p off
    expect (6 :: Word8) =<< peekByteOff p (off + 4)
    expect imported =<< gpeekByteOff p off

    fillBytes p 0x5a 32
    checkRoundTrip p off (8, 4) imported
    let enclosing = WithImported 1 imported 8
    fillBytes p 0x5a 32
    checkRoundTrip p off (16, 4) enclosing
    expect (1 :: Word8) =<< peekByteOff p off
    expect (0x1234 :: Word32) =<< peekByteOff p (off + 4)
    expect (6 :: Word8) =<< peekByteOff p (off + 8)
    expect (8 :: Word8) =<< peekByteOff p (off + 12)
    expect (0x5a :: Word8) =<< peekByteOff p (off + 16)

#ifdef GSTORABLE_SUMTYPES
    -- Reading the sum tag must not prevent folding the field before it.
    forM_ [Small 75, Large 400 21] $ \s -> do
      checkRoundTrip p off (20, 4) (WithSum (ImportedField 17) s 991)
      expect (17 :: Word32) =<< peekByteOff p off
      expect (991 :: Word32) =<< peekByteOff p (off + 16)
#endif

    let special = ImportedSpecial (ExternalPair (ImportedField 42) 6)
    checkRoundTrip p off (8, 4) special
    expect (42 :: Word32) =<< peekByteOff p off
    expect (6 :: Word8) =<< peekByteOff p (off + 4)

    let identity = ImportedIdentity (ExternalPair (Identity (ImportedField 71)) 9)
    fillBytes p 0x5a 32
    checkRoundTrip p off (8, 4) identity
    expect (71 :: Word32) =<< peekByteOff p off
    expect (9 :: Word8) =<< peekByteOff p (off + 4)

    let nested = NestedExternal 2 external 0x7654
        envelope = Envelope 17 (Request nested 39)
    fillBytes p 0x5a 32
    checkRoundTrip p off (24, 4) (ImportedNested envelope)
    expect (17 :: Word32) =<< peekByteOff p off
    expect (2 :: Word8) =<< peekByteOff p (off + 4)
    expect (0x1234 :: Word32) =<< peekByteOff p (off + 8)
    expect (6 :: Word8) =<< peekByteOff p (off + 12)
    expect (0x7654 :: Word16) =<< peekByteOff p (off + 16)
    expect (39 :: Word32) =<< peekByteOff p (off + 20)
    fillBytes p 0x5a 32
    let boxed = ExternalBox (External (ImportedField 0x4321) 47)
    checkRoundTrip p off (12, 4) (ImportedBox (ExternalPair boxed 31))
    expect (0x4321 :: Word32) =<< peekByteOff p off
    expect (47 :: Word8) =<< peekByteOff p (off + 4)
    expect (31 :: Word8) =<< peekByteOff p (off + 8)
    fillBytes p 0x5a 32
    checkRoundTrip p off (24, 4) (WithExternal nested boxed)
    expect (0x4321 :: Word32) =<< peekByteOff p (off + 16)
    expect (47 :: Word8) =<< peekByteOff p (off + 20)

main :: IO ()
main = do
  setEnv runtimeMarker "1"
  setEnv "DERIVE_STORABLE_PLUGIN_STATIC_SIZE" "1"
  expect 1 (gsizeOf (Late 0))
  expect 1 (galignment (Late 0))
  checkSmall
  checkPairs
  checkIndices
  checkAddresses
  checkWide
  checkProducts
  checkLocal
  checkLayers
  checkImports
