# The HaskellR project

![Continuous integration](https://github.com/tweag/HaskellR/workflows/Continuous%20integration/badge.svg?branch=master)

* Website: https://tweag.github.io/HaskellR
* Mailing list: [Google Groups](https://groups.google.com/group/haskellr)

The HaskellR project provides an environment for efficiently
processing data using Haskell or R code, interchangeably. HaskellR
allows Haskell functions to seamlessly call R functions and *vice
versa*. It provides the Haskell programmer with the full breadth of
existing R libraries and extensions for numerical computation,
statistical analysis and machine learning.

## Getting Started & Documentation

All documentation is available on the
[HaskellR website](https://tweag.github.io/HaskellR).

## Threading and safety

R is single-threaded. The R interpreter, including every call into its C API,
must be run on the application's main OS thread — the thread that called
`initialize`. The `R` monad's region type enforces resource lifetimes, not OS
thread affinity, and `inline-r` does not check the current thread at runtime.
Calling R from another thread, or concurrently from several threads, can
corrupt R's heap or global state.

- `initialize`, `finalize`, all `R`/`MonadR` actions, `runRegion`,
  `refresh`, `eventLoopSelect` and `drainReleases` must run on the R thread.
- GHC finalizers never call R directly. They enqueue object releases, which
  are processed on R entry points or by calling `drainReleases` on the R
  thread.
- `withEventLoopBusy` runs a Haskell callback on a worker thread while the R
  thread pumps events and executes R actions submitted through the executor
  supplied to the callback. Code on the worker thread must not call R except
  through that executor.
- `registerREvents` integrates R input handlers with the GHC event manager,
  but currently invokes R callbacks on the GHC event-manager thread. It is
  therefore not a thread-safe substitute for running event processing on the R
  thread; use `refresh` or `withEventLoopBusy` when callbacks may access R.
- Interactive GHCi use requires `-fno-ghci-sandbox`; see the FAQ.

See [How the R interpreter is embedded](docs/docs/how-r-interpreter-is-embedded.md)
for the full threading and event-loop model.

## Developing HaskellR

This project uses Stack. See the [stack documentation][stack-docs] for
further information on how to build, run tests and benchmarks, or
build the API documentation. You can do all of that at once with

```
$ stack build --test --haddock --bench
```

Optionally, pass in the `--nix` flag to all commands if you have the
[Nix][nix] package manager installed. Nix can populate a *local* build
environment including all necessary system dependencies without
touching your global filesystem. Use it as a cross-platform
alternative to Docker.

[nix]: http://nixos.org/nix
[stack-docs]: https://docs.haskellstack.org/en/stable/GUIDE/

## License

Copyright (c) 2013-2015 Amgen, Inc.
Copyright (c) 2015-2022 Tweag I/O Limited.

All rights reserved.

HaskellR is free software, and may be redistributed under the terms
specified in the [LICENSE](LICENSE) file.
