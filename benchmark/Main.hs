{-# LANGUAGE CPP #-}

import Criterion.Main
import Criterion.Types
import TestCases
import TestCasesOptimized
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils (new)
import Foreign.Ptr
import Foreign.Storable
import Foreign.Storable.Generic ()

import Control.DeepSeq

-- Allocate outside the measured operation and use a valid tag for sum types.
buffer :: IO (Ptr a) -> (Ptr a -> Benchmark) -> Benchmark
#if MIN_VERSION_criterion(1,2,0)
buffer setup = envWithCleanup setup free
#else
buffer = env
#endif

{-# INLINE peekBench #-}
peekBench :: (Storable a, NFData a) => String -> a -> Benchmark
peekBench name value =
    buffer (new value) $ \ptr -> bench name $ nfIO (peek ptr)

{-# INLINE pokeBench #-}
pokeBench :: Storable a => String -> a -> Benchmark
pokeBench name value =
    buffer malloc $ \ptr -> bench name $ nfIO (poke ptr value)

singularTests :: [Benchmark]
singularTests =
   [ bgroup "sizeOf" $ 
       [ bgroup "Handwritten" $
           [ bench "C1" $ nf sizeOf c1hw_def
           , bench "C2" $ nf sizeOf c2hw_def
           , bench "C3" $ nf sizeOf c3hw_def
           , bench "C4" $ nf sizeOf c4hw_def
           , bench "C5" $ nf sizeOf c5hw_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf sizeOf s1hw_def
           , bench "S2" $ nf sizeOf s2hw_def
#endif
           ]
       
       , bgroup "GStorable" $
           [ bench "C1" $ nf sizeOf c1_def
           , bench "C2" $ nf sizeOf c2_def
           , bench "C3" $ nf sizeOf c3_def
           , bench "C4" $ nf sizeOf c4_def
           , bench "C5" $ nf sizeOf c5_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf sizeOf s1_def
           , bench "S2" $ nf sizeOf s2_def
#endif
           ]
       , bgroup "Optimized" $
           [ bench "C1" $ nf sizeOf c1o_def
           , bench "C2" $ nf sizeOf c2o_def
           , bench "C3" $ nf sizeOf c3o_def
           , bench "C4" $ nf sizeOf c4o_def
           , bench "C5" $ nf sizeOf c5o_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf sizeOf s1o_def
           , bench "S2" $ nf sizeOf s2o_def
#endif
           ]
       ]
   , bgroup "alignment" $ 
       [ bgroup "Handwritten" $
           [ bench "C1" $ nf alignment c1hw_def
           , bench "C2" $ nf alignment c2hw_def
           , bench "C3" $ nf alignment c3hw_def
           , bench "C4" $ nf alignment c4hw_def
           , bench "C5" $ nf alignment c5hw_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf alignment s1hw_def
           , bench "S2" $ nf alignment s2hw_def
#endif
           ]
       , bgroup "GStorable" $
           [ bench "C1" $ nf alignment c1_def
           , bench "C2" $ nf alignment c2_def
           , bench "C3" $ nf alignment c3_def
           , bench "C4" $ nf alignment c4_def
           , bench "C5" $ nf alignment c5_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf alignment s1_def
           , bench "S2" $ nf alignment s2_def
#endif
           ]
       , bgroup "Optimized" $
           [ bench "C1" $ nf alignment c1o_def
           , bench "C2" $ nf alignment c2o_def
           , bench "C3" $ nf alignment c3o_def
           , bench "C4" $ nf alignment c4o_def
           , bench "C5" $ nf alignment c5o_def
#ifdef GSTORABLE_SUMTYPES
           , bench "S1" $ nf alignment s1o_def
           , bench "S2" $ nf alignment s2o_def
#endif
           ]
       ]
   , bgroup "peek" $
       [ bgroup "Handwritten" $
           [ peekBench "C1" c1hw_def
           , peekBench "C2" c2hw_def
           , peekBench "C3" c3hw_def
           , peekBench "C4" c4hw_def
           , peekBench "C5" c5hw_def
#ifdef GSTORABLE_SUMTYPES
           , peekBench "S1" s1hw_def
           , peekBench "S2" s2hw_def
#endif
           ]
       , bgroup "GStorable" $
           [ peekBench "C1" c1_def
           , peekBench "C2" c2_def
           , peekBench "C3" c3_def
           , peekBench "C4" c4_def
           , peekBench "C5" c5_def
#ifdef GSTORABLE_SUMTYPES
           , peekBench "S1" s1_def
           , peekBench "S2" s2_def
#endif
           ]
       , bgroup "Optimized" $
           [ peekBench "C1" c1o_def
           , peekBench "C2" c2o_def
           , peekBench "C3" c3o_def
           , peekBench "C4" c4o_def
           , peekBench "C5" c5o_def
#ifdef GSTORABLE_SUMTYPES
           , peekBench "S1" s1o_def
           , peekBench "S2" s2o_def
#endif
           ]
       ] 
  , bgroup "poke" $
      [ bgroup "Handwritten" $     
          [ pokeBench "C1" c1hw_def
          , pokeBench "C2" c2hw_def
          , pokeBench "C3" c3hw_def
          , pokeBench "C4" c4hw_def
          , pokeBench "C5" c5hw_def
#ifdef GSTORABLE_SUMTYPES
          , pokeBench "S1" s1hw_def
          , pokeBench "S2" s2hw_def
#endif
          ]
      , bgroup "GStorable" $
          [ pokeBench "C1" c1_def
          , pokeBench "C2" c2_def
          , pokeBench "C3" c3_def
          , pokeBench "C4" c4_def
          , pokeBench "C5" c5_def
#ifdef GSTORABLE_SUMTYPES
          , pokeBench "S1" s1_def
          , pokeBench "S2" s2_def
#endif
          ]
      , bgroup "Optimized" $
          [ pokeBench "C1" c1o_def
          , pokeBench "C2" c2o_def
          , pokeBench "C3" c3o_def
          , pokeBench "C4" c4o_def
          , pokeBench "C5" c5o_def
#ifdef GSTORABLE_SUMTYPES
          , pokeBench "S1" s1o_def
          , pokeBench "S2" s2o_def
#endif
          ]
      ]
  ]

main :: IO ()
main = defaultMain singularTests
