# Revision history for generic-storable-plugin

## Unreleased

* Correct the last two offsets of the handwritten `S2hwc` benchmark and
  initialise Criterion reads. Check all benchmark layouts and round
  trips against the handwritten instances.
* Support GHC 9.8 through 9.14, including the simplifier change in 9.14.2
  ([PR #15](https://github.com/mkloczko/derive-storable-plugin/pull/15)).
* Keep recursive helper groups in scope and give their local copies fresh
  names to avoid duplicate symbols. Add client and Core regression tests.
* Fold static field offsets across the supported GHC versions, including
  computed field indices, call-stack arguments to `!!` and inlined list
  indexing loops. Fold sum payload alignment and constructor counts.
  Defer inlining so callers in the instance module use the optimised
  methods too. Test both static and runtime-dependent layouts.
* Preserve whole methods on evaluation failure. Leave failed lookups
  and opaque indices in their original branches. Order substitutions by
  Core dependencies, including wrapped fields and calls within one instance.
* Keep shared definitions in scope when optimising reads and writes.
  Fold offsets in floated helpers without copying unrelated state into
  the generated methods. Preserve sharing between helper functions
  when checking dependencies and evaluating layouts. Fold static reads
  before runtime tags and keep conditional indices lazy.
* Optimise concrete specialisations and local calls to handwritten methods.
  Report skipped polymorphic methods consistently. Recognise indexing
  loops under debug annotations and in join points.
* Handle nested field counts in wide records on GHC 8.2 and 8.4. Keep
  custom list traversals and opaque indices lazy under coverage builds.
  Match literal and function type arguments. Help GHC 9.14 match
  specialisations that depend on other specialisations or on literal
  `KnownNat` dictionaries.
* Use the instance dictionary to distinguish `GStorable` methods from
  identically named methods of other classes.
* Fold layouts for newtypes deriving `GStorable` and for records containing
  them. Handle local methods and imported `INLINE` methods, including those
  grouped recursively when GHC specialises a caller. Follow imported
  `INLINE` size and alignment methods through nested records and constant
  layouts through chains of newtypes.
* Require `derive-storable >= 0.3.1.1` for `+sumtypes` and exercise sum
  types with Core Lint in CI. Keep the existing default bounds.

## 0.2.3.7  -- 2023-05-07

* Adding support for GHC 9.6.1 [thanks to TristanCacqueray](https://github.com/mkloczko/derive-storable-plugin/pull/12)

## 0.2.3.6  -- 2022-10-30

* Adding support for GHC 9.4.2 [thanks to amasgen](https://github.com/mkloczko/derive-storable-plugin/pull/10).

## 0.2.3.5  -- 2022-04-03

* Adding support for GHC 9.2.1 [thanks to dpwiz](https://github.com/mkloczko/derive-storable-plugin/pull/6).

## 0.2.3.4  -- 2021-07-12

* Adding support for GHC 9.0.1

## 0.2.3.3  -- 2020-12-05

* Put a comma in a wrong place.

## 0.2.3.2  -- 2020-12-04

* Compiler marked as pure.

## 0.2.3.1  -- 2020-11-28

* Support for derive-storable 0.3.0.0

## 0.2.3.0  -- 2020-03-23

* Support for derive-storable 0.2.0.0
* Bump to 8.8
* Prepared for 8.10

## 0.2.2.0  -- 2018-09-29

* Bump to 8.6

## 0.2.1.0  -- 2018-03-20

* Bump to 8.4

## 0.2.0.0  -- 2017-11-04

* Support for GHC 8.2.*. 
* Added benchmarks.

## 0.1.0.3  -- 2017-01-08

* Added tests.
* Added TravisCI builds.

## 0.1.0.2  -- 2016-09-11

* Changed generic-storable to derive-storable in README.md
* Added README.md to the package


## 0.1.0.0  -- 2016-09-08

* First version. Released on an unsuspecting world.
