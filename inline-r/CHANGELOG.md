# Change Log

## 1.1.0 - 2026-12-24

* Breaking change: `Language.R.GC.automatic` now returns a `ForeignSEXP` and
  `automaticSome` returns a `SomeForeignSEXP`. Access the underlying `SEXP`
  through `withForeignSEXP` / `withSomeForeignSEXP`; this keeps automatically
  managed objects alive for the whole callback.
* Breaking change: `[rsafe| .. |]` now returns `SomeForeignSEXP`.
* Export `ForeignSEXP`, `foreignSEXP`, `withForeignSEXP` and `drainReleases`
  from `Foreign.R`.
* Fix automatic memory management releasing R objects early, and make GHC
  finalizers queue releases for the R thread instead of calling
  `R_ReleaseObject` directly.
* Fix escaped vector pointers by replacing `unsafeToPtr` with `withVectorPtr`,
  and use R's `SET_STRING_ELT` / `SET_VECTOR_ELT` for pointer-element vector
  writes and copies to honor the GC write barrier.
* Fix `removeInputHandler` leaving `R_InputHandlers` pointing at freed memory:
  it now takes the address of the head pointer, and the event loop reads the
  head fresh from `R_InputHandlers` instead of using a cached snapshot.
* Fix `registerREvents` skipping R input handlers: R does not maintain the
  `inputHandlerActive` field, so registration now skips handlers without a
  callback or with a negative fd instead. This restores delivery of R input
  handler events (for example X11 graphics events) through the GHC event
  manager.
* Fix `parseEval` reading element 0 of an empty expression vector for
  whitespace, comment-only or empty input. It now checks the vector length and
  uses `readVector`, returning R's `NULL` when there are no expressions.
* Replace `unsafeInlineIO` with `unsafePerformIO` for `hexp`, `typeOf`,
  vector indexing/conversion helpers and `unsafeWithByteString`, preventing GHC
  from duplicating effectful R operations such as `R_PreserveObject`.
* Guard fallible R API calls (`allocVector`, `mkCharCE`, `mkCharLenCE`,
  `setAttribute`, `findFun`, `protect`, `readVector`, `writeVector`,
  `writeString` and `length`) with `R_ToplevelExec`, converting R errors into
  `RError` exceptions instead of longjmping through Haskell frames. Validate
  vector lengths, string lengths and vector indices on the Haskell side, and
  reject `Text` literals containing NUL characters before calling R.
* Catch exceptions escaping Haskell callbacks exported to R and turn them into
  R errors. Generate the R-side wrapper with the callback's real arity so calls
  with too few or too many arguments are rejected by R instead of reaching a
  mismatched C callback.
* Support Haskell callbacks of arbitrary arity: keep the direct per-arity
  trampolines for arities up to 12, and use a generic trampoline passing the
  arguments as an R list for higher arities.
* Fix protection-stack leaks when expression evaluation or protected vector
  construction fails with an exception. Elements are now protected with
  exception-safe helpers so `unprotect` also runs on error paths.
* Reject reinitialization after `finalize` and make R actions fail with a clear
  `RError` once the interpreter has been finalized. Register R callback
  finalizers with `onexit = FALSE` so they do not run during `endEmbeddedR`.
* Add `Language.R.Matcher.genericList` to map a matcher over all elements of
  a generic R list without requiring a length bound.
* Add matcher helpers to convert atomic R vectors into `Data.Vector.SEXP`
  vectors (`vector`, `logicalVector`, `intVector`, `realVector`,
  `complexVector`, `rawVector`).
* `Language.R.Matcher.list` now also accepts generic R lists (@VECSXP@) in
  addition to pairlists.
* Add an `NFData` instance for `Data.Vector.SEXP.Vector` and `Logical`.
* Document the R main-thread requirement, finalizer release queue and event-loop
  model in the README, the embedding documentation and the relevant Haddock
  comments.
* Add `withEventLoopBusy` to run a callback in a worker thread while the
  current R thread pumps R events and executes queued R actions through the
  supplied executor. This allows ordinary blocking Haskell IO in the callback
  without blocking R event handling.
* Replace runtime element-type dispatch in `writeSEXPElement`,
  `copySEXPElements` and `moveSEXPElements` with static `VectorElement`
  instances. Pointer-valued elements use R's setters and no longer go through
  size/alignment checks on every write; remove the invalid `WeakRef` handling.

## 1.0.3 - 2026-12-16

* Support for R >= 4.6
* Support of ghc 9.12
* Setting limit in the interactive mode was disabled on darwin.
  In order to completely disable it use `H_DISABLE_INCREASE_STACK_SIZE` should
  be set.
* R API replacements were used instead of a non-API entry points

## 1.0.2 - 2025-07-11

* Support R 4.5

## 1.0.1 - 2023-05-22
* Populate `R_LIBS` environment variable when starting R (#393)
* Map backslashes to forwardslashes in temp file names under Windows (#399)
* Relax upper bounds for GHC 9.6
* Fix imports for compatibility with mtl-2.3 (#414)

## 1.0.0 - 2022-11-11
* Support for R >= 4.2.
* Support for GHC 9 and GHC 9.2.
* Breaking change: remove `unhexp`, `pokeInfo`, `mark` and `named`.
* Breaking change: `HExp` no longer has a `Storable` instance.
* Breaking change: some fields of SEXPInfo have been removed.
* Breaking change: `Special` and `Primitive` constructors of `HExp` no
  longer carry any information. R-4.2 makes these forms completely
  opaque.
* Process quasiquotes using an instance of the R interpreter in
  a separate process. This improves support on macOS.

## 0.10.5 - 2020-11-16
* Support aeson >= 2

## 0.10.1 - 2018-03-12
* MonadFail instance to R.

## 0.10 - 2018-03-10
* inline-r supports running on FreeBSD
* Fixed Lock system during QQ-generation
* Support for new vector API.

## 0.9.2 - 2018-06-29
* GHC 8.4 compatibility
* Add Literal instance for 'Text'

## 0.9.1 - 2018-01-26
* Droped c2hs usage. Fixes installation on macOS.
* Fix QQ generation. Fixed possible resource free during QQ generation.

## 0.9.0.2 - 2016-10-23
* Fix build on ghc-8.2.
* Introduce Matcher API.

## 0.9.0 - 2016-06-20

* Breaking change: Rewrite of the `H.Prelude` module API.
* Reexport more modules from Language.R.
* Windows support for inline-r and H.
* Partially move away from c2hs internally: too many bugs on Windows.
* Export `PrintR` type class.
* Loosen the constraints of a few `HExp` constructors.
* Deprecate `parseFile`, `parseText`, `string` and `strings`.

## 0.8.0 - 2016-01-24

### Changed

* Rewritten R quasiquoter. Compile times now much faster than before
  for large quasiquotes.
* Assignments are now local by default. Use <<- to assign in global
  environment.

### Added

* vector-0.11 compatibility.
* Included in LTS-5.
* Vectors can now be sliced starting from arbitrary indexes. Slices
  were previously restricted to 0-based slices.

### Fixed

* Memory tests are now --enable-strict-barrier clean.
* Remove memory leak when allocating new vectors via
  `Data.Vector.SEXP` API.

## 0.7.3.0 - 2015-12-08

* Skip R's own signal handlers during init. They would otherwise
  interfere with signal delivery e.g. regarding socket conditions.
* stack --nix support.

## 0.7.2.0 - 2015-11-24

* OS X El Capitan support.

## 0.7.1.0 - 2015-09-14

* Fix vector copying.

## 0.7.0.0 - 2015-09-07

* First public release.
