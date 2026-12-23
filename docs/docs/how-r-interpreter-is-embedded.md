---
title: How the R interpreter is embedded
id: how-r-interpreter-is-embedded
---

We embed an instance of the R interpreter using R's C API, documented
in the [Writing R extensions][R-exts] document. R only allows at most
one instance of the interpreter in any given process. Furthermore,
R's C API has the following important constraints:

* *it is not thread-safe or reentrant*, so only one thread may access
  the R interpreter at any one time,
* the R interpreter *must* be run on the program's main thread.
  Otherwise you will experience strange call-stack, signalling and
  graphical-event behaviour. See the [FAQ](faq.html).

[R-exts]: http://cran.r-project.org/doc/manuals/r-release/R-exts.html

## Thread ownership

The R main OS thread is the thread that called `initialize` /
`withEmbeddedR`, and all calls into R must happen there. This includes
`R` and `MonadR` actions, `runRegion`, `unsafeRunRegion`, `refresh`,
`eventLoopSelect`, `drainReleases` and any R callbacks. Do not call R
from a `forkIO` thread.

The `R` monad's region type controls the lifetime of R handles; it is
not an OS-thread affinity check. `inline-r` does not check the current
thread at runtime, so keeping R on the R thread is the caller's
responsibility. In particular, `runRegion` does not move an action to
the R thread; it runs the action on whichever thread calls it.

## Finalizers and object release

GHC finalizers must not call into R. `ForeignSEXP` finalizers therefore
only enqueue object pointers for release. The queue is drained on the R
thread at R entry points and at region entry and exit. A Haskell caller
can also force draining with `drainReleases`, but must do so on the R
thread and must not run it concurrently with another R call.

## Event loops and callbacks

R's graphical-event handlers are R input handlers. They must be
serviced on the R thread:

* `refresh` processes one available batch of R events and returns.
* `eventLoopSelect` runs R's select-based event loop forever.
* `withEventLoopBusy` runs a Haskell callback in a worker thread while
  the current R thread pumps events and executes R actions submitted
  through the executor passed to the callback. The worker thread may
  perform ordinary blocking Haskell I/O, but it must not call R directly.

`registerREvents` registers R input handlers with the GHC event manager.
Currently the registered callbacks are invoked by the GHC event manager
on its own thread, not the R thread. That does not satisfy R's
main-thread requirement, so `registerREvents` should not be used when
those callbacks may call R; use the R-thread event-processing functions
above instead.

The event loop constraint is a particular problem for H/GHCi: GHCi
insists on running the read-eval-print loop on the main thread, while R
insists on running its own event processing on the main thread as well.
Since there is no way to mesh GHCi's loop with R's event loop, H forces
the user to trigger event processing iterations explicitly, by calling
`Language.R.Event.refresh` (or `H.refresh`) at the prompt. Interactive
interfaces that drive their own event loop should use
`withEventLoopBusy` or otherwise ensure R event processing and all R
calls remain on the R thread.
