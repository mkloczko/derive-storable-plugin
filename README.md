# Introduction

[![Hackage](https://img.shields.io/hackage/v/derive-storable-plugin.svg)](https://hackage.haskell.org/package/derive-storable-plugin) [![Build Status](https://github.com/mkloczko/derive-storable-plugin/workflows/Haskell-CI/badge.svg)](https://github.com/mkloczko/derive-storable-plugin/actions?query=workflow%3AHaskell-CI)

The goal of `derive-storable-plugin` is to support the [derive-storable](http://hackage.haskell.org/package/derive-storable) package. It introduces optimisations to GStorable methods derived using GHC.Generics at core-to-core passes. 

# Compiler support

The plugin accepts `ghc` and `ghci` versions `>= 8.2 && < 9.15`. Build the
plugin and your application with the same GHC and enable `-O1` or `-O2` so
the simplifier and specialiser run. CPP selects the compiler API at build
time. No version-specific flags are needed.

| GHC releases | How the plugin finds simplifier phase zero |
| --- | --- |
| 8.2 through 9.4 | Read `sm_phase` directly from the simplifier mode and match `Phase 0`. |
| 9.6 through 9.14.1 | Read the mode through `so_mode` and match `Phase 0`. |
| 9.14.2 and later in the 9.14 series | Match `SimplPhase (Phase 0)` in the new phase type. |

`cabal test all` runs the C layout checks, a round trip using a recursive
size helper and a direct Core substitution test. The last check exercises
the same recursive group on every GHC regardless of simplifier output.

# Usage

Just add a `-fplugin=Foreign.Storable.Generic.Plugin` flag and you're set. You might also want to pass a verbosity flag -vX, where X is either 0,1 or 2. By default the verbosity flag is set to `-v1`. 


```haskell
{-# LANGUAGE DeriveGeneric, DeriveAnyClass #-}
{-# OPTIONS_GHC -fplugin=Foreign.Storable.Generic.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Foreign.Storable.Generic.Plugin:-v1 #-} 
module Main where

import GHC.Generics

import Foreign.Storable.Generic
import Foreign.Ptr
import Foreign.Marshal.Alloc

data Point = Point {
    x :: Float,
    y :: Float
    } deriving (Show, Read, Generic, GStorable)

main = do
    let val = Point 0.0 10.0
    ptr <- malloc :: IO (Ptr Point)
    putStrLn "Created a ptr with value of"
    print =<< peek ptr
    poke ptr val
    putStrLn "And now the value of ptr is:"
    print =<< peek ptr
```

# Benchmarks

The bundled Criterion suite compares handwritten `Storable` instances,
plain `GStorable` and plugin-optimised `GStorable` on the same fixtures.
Each group measures `sizeOf`, `alignment`, `peek` and `poke`. The read tests
start from a valid sample, with allocation and setup outside the timed action.

Run the fixture checks before measuring performance.

```sh
cabal test derive-storable-plugin:test:handwritten-parity
cabal bench derive-storable-plugin:bench:plugin-benchmark --enable-optimization=2
```

The test compares sizes, alignments and bytes, and checks round trips at
both zero and nonzero offsets. It covers five products by default. To
check every constructor of the two sum types, enable `+sumtypes` in both
`derive-storable` and `derive-storable-plugin`.

The following chart comes from the earlier
[derive-storable-benchmark](https://www.github.com/mkloczko/derive-storable-benchmark/tree/plugin)
suite compiled with `-O1`.

![Benchmarks](https://raw.githubusercontent.com/mkloczko/derive-storable-plugin/images/benchmarks/O1.png)
