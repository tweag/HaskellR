---
title: Examples in the test suite
id: tests-as-examples
---

The `inline-r` test suite currently contains the most complete set of
worked examples for several features. This page links to the relevant
test modules.

* [`test-qq.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/test-qq.hs)
  — R quasiquotation, splicing Haskell values, calling Haskell
  functions from R, R closures and higher-order R functions,
  mutable/immutable vectors, `rsafe`, and garbage-collection torture.
* [`Test/FunPtr.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/FunPtr.hs)
  — calling Haskell callbacks from R, callback arities, wrong-arity
  errors, argument-decoding errors, and Haskell exceptions converted
  to R errors.
* [`Test/Literal.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/Literal.hs)
  — `Literal` conversions between Haskell and R types and error
  handling for invalid literals and out-of-range vector access.
* [`Test/GC.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/GC.hs)
  — automatic memory management and interaction with R garbage
  collection.
* [`Test/Regions.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/Regions.hs)
  — region lifetimes and protection-stack balance.
* [`Test/Vector.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/Vector.hs)
  — `Data.Vector.SEXP` vectors, copying and storage.
* [`Test/Matcher.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/Matcher.hs)
  — matching and analyzing R values.
* [`Test/Event.hs`](https://github.com/tweag/HaskellR/blob/master/inline-r/tests/Test/Event.hs)
  — R input handlers, GHC event-manager integration, and
  `withEventLoopBusy`.

The `examples/` directory in the repository also contains complete
programs, including
[`examples/nls`](https://github.com/tweag/HaskellR/tree/master/examples/nls)
and
[`examples/nls2`](https://github.com/tweag/HaskellR/tree/master/examples/nls2).
