-- |
-- Copyright: (C) 2015 Tweag I/O Limited.
--
-- Helper module for writing event loops that mesh with R events.
--
-- Events in R are dispatched from a number of file descriptors. The R runtime
-- maintains a list of "input handlers", essentially a set of file descriptors
-- together with callbacks for each one, invoked whenever the file descriptor
-- becomes available for reading. This module exports functions for dispatching
-- on both R events and Haskell events simultaneously, using "GHC.Event", which
-- is based on epoll/kqueue/poll under the hood for efficient and scalable event
-- dispatching.
--
-- Event dispatching and processing is in particular necessary for R's GUI to be
-- responsive. For a consistent user experience, you should arrange for all GUI
-- related events to be dispatched from a single thread, ideally the program's
-- main thread. In fact on some platforms, most notably OS X (darwin), you
-- /must/ use the main thread.
--
-- Event loops can be constructed in one of two ways:
--
--   1. 'eventLoopPoll', which uses GHC's @poll(2)@ (and related syscalls) based
--   efficient and scalable mechanisms for event dispatch;
--
--   2. 'eventLoopSelect', which uses R's @select(2)@ based mechasism.
--
-- __NOTE:__ in GHC 7.8 and 7.10, 'eventLoopPoll' is currently unusable, due to
-- a number of functions from the event API not being exported like they were
-- previously.

{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Language.R.Event
  ( forIH
  , forIH_
  , registerREvents
  , eventLoopPoll
  , eventLoopSelect
  , refresh
  , withEventLoopBusy
  ) where

import Control.Applicative
import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.STM
import Control.DeepSeq (NFData)
import Control.Exception (SomeException, mask, onException, throwIO, try)
import Control.Monad (forever, join)
import Control.Monad.R.Class
import Data.Maybe (catMaybes)
import qualified Foreign.R.EventLoop as R
import qualified GHC.Conc (registerDelay)
import qualified GHC.Event as Event
import qualified Language.R.Instance as Instance
import Language.R.Globals (inputHandlersPtr)
import Foreign (FunPtr, Ptr, nullFunPtr, nullPtr, peek)
import Prelude -- Silence AMP warning.

-- | A request from a worker thread to run an R action on the R thread.
data RRequest = forall a s. NFData a => RRequest (Instance.R s a) (TMVar (Either SomeException a))

runRRequest :: RRequest -> IO ()
runRRequest (RRequest action response) = do
  result <- try (Instance.unsafeRunRegion action)
  atomically $ putTMVar response result

-- | Iterate over each input handler in a chain.
forIH :: Ptr R.InputHandler -> (R.InputHandler -> IO a) -> IO [a]
forIH ihptr f
  | ihptr == nullPtr = return []
  | otherwise = do
    ih <- peek ihptr
    (:) <$> f ih <*> forIH (R.inputHandlerNext ih) f

-- | Variant of 'forIH' that throws away the result.
forIH_ :: Ptr R.InputHandler -> (R.InputHandler -> IO ()) -> IO ()
forIH_ ihptr f
  | ihptr == nullPtr = return ()
  | otherwise = do
    ih <- peek ihptr
    f ih
    forIH_ (R.inputHandlerNext ih) f

foreign import ccall "dynamic" invokeIO :: FunPtr (IO ()) -> IO ()
foreign import ccall "dynamic" invokeCallback :: FunPtr (Ptr () -> IO ()) -> Ptr () -> IO ()

-- | Register all R input handlers with the given event manager. Set an alarm to
-- process polled events if @R_wait_usec@ is non-zero. Returns keys useful for
-- unregistering input handlers.
--
-- /Warning:/ the registered callbacks are invoked by the GHC event manager on
-- its own thread. R callbacks must run on the R main thread, so this function
-- does not provide a thread-safe way to service callbacks that call into R.
-- Use 'refresh' or 'withEventLoopBusy' when R event processing must happen on
-- the R thread.
registerREvents
  :: MonadR m
  => Event.EventManager
  -> m ([Event.FdKey], Maybe Event.TimeoutKey)
registerREvents emgr = io $ do
    tmgr <- Event.getSystemTimerManager
    handlers <- peek inputHandlersPtr
    fdkeys <- forIH handlers $ \R.InputHandler{..} ->
      -- R does not maintain @inputHandlerActive@: handlers are allocated with
      -- zero-initialized fields and R's own event loop ignores the field. Do
      -- not filter on it. Skip the synthetic stdin handler (which has no
      -- callback and may have fd -1), and skip handlers without callbacks.
      if inputHandlerCallback == nullFunPtr || inputHandlerFD < 0
        then return Nothing
        else do
          let action _ _ = invokeCallback inputHandlerCallback inputHandlerUserData
#if MIN_VERSION_base(4,8,1)
          Just <$> Event.registerFd emgr action inputHandlerFD Event.evtRead Event.MultiShot
#elif MIN_VERSION_base(4,8,0)
          fail "registerREvents not implementable in GHC 7.10.1. Use 7.10.2."
#else
          Just <$> Event.registerFd emgr action inputHandlerFD Event.evtRead
#endif
    usecs <- peek R.pollingPeriod
    gusecs <- peek R.graphicsPollingPeriod
    let eusecs
          | usecs == 0 && gusecs == 0 = 10000
          | usecs == 0 || gusecs == 0 = max usecs gusecs
          | otherwise = min usecs gusecs
    mbtkey <- case 0 < eusecs of
      True -> do
        let action = do
              peek R.polledEvents >>= invokeIO
              peek R.graphicsPolledEvents >>= invokeIO
        Just <$> Event.registerTimeout tmgr (fromIntegral usecs) action
      False -> return Nothing
    return (catMaybes fdkeys, mbtkey)

-- | Process events in a loop. Uses a new GHC event manager under the hood. This
-- function should be called from the main thread. It never returns.
--
-- Currently unimplemented.
eventLoopPoll :: MonadR m => m ()
eventLoopPoll = error "Unimplemented."

-- | Process events in a loop. Uses R's @select()@ mechanism under the hood.
-- This function must be called from the R thread; it never returns.
eventLoopSelect :: MonadR m => m ()
eventLoopSelect =
    io $ forever $ do
      usecs <- peek R.pollingPeriod
      gusecs <- peek R.graphicsPollingPeriod
      let eusecs
            | usecs == 0 && gusecs == 0 = 10000
            | usecs == 0 || gusecs == 0 = max usecs gusecs
            | otherwise = min usecs gusecs
      R.checkActivity eusecs 1 >>= \ready -> do
        handlers <- peek inputHandlersPtr
        R.runHandlers handlers ready

-- | Manually trigger processing all pending events. Useful when at an
-- interactive prompt and no event loop is running. Must be called on the R
-- thread.
refresh :: MonadR m => m ()
refresh = io $ do
    ready <- R.checkActivity 0 1
    handlers <- peek inputHandlersPtr
    R.runHandlers handlers ready

-- | Run an external event-processing loop on the current (R) thread while a
-- callback runs in a separate Haskell thread.
--
-- The callback receives an action runner. Every R action passed to the runner
-- is executed on the event-loop thread, one at a time, while the callback
-- thread may perform ordinary blocking Haskell IO (for example @getLine@).
-- Exceptions from R actions are rethrown in the callback thread, and an
-- exception escaping the callback is rethrown by 'withEventLoopBusy'.
--
-- This function must be called on the R thread (normally the application's
-- main OS thread). The callback runs on a separate Haskell thread and must not
-- call R directly; all R operations from the callback must go through the
-- supplied executor.
--
-- R events are pumped periodically with 'refresh'. The callback result is
-- returned as soon as the callback finishes.
withEventLoopBusy
  :: forall b .
     ((forall a s. NFData a => Instance.R s a -> IO a) -> IO b)
  -> IO b
withEventLoopBusy action = mask $ \restore -> do
    queue <- newTQueueIO
    done <- newEmptyTMVarIO :: IO (TMVar (Either SomeException b))
    let execute :: forall a s. NFData a => Instance.R s a -> IO a
        execute r = do
          response <- newEmptyTMVarIO
          atomically $ writeTQueue queue (RRequest r response)
          result <- atomically $ takeTMVar response
          either throwIO return result
    tid <- forkIOWithUnmask $ \unmask -> do
      result <- try (unmask (action execute))
      atomically $ putTMVar done result
    delay <- GHC.Conc.registerDelay pollInterval
    let loop d = join $ atomically $
          (finish <$> takeTMVar done)
            `orElse`
          (do fired <- readTVar d
              check fired
              return (Instance.runRegion refresh >> GHC.Conc.registerDelay pollInterval >>= loop))
            `orElse`
          (do request <- readTQueue queue
              return (runRRequest request >> loop d))
        finish :: Either SomeException b -> IO b
        finish = either throwIO return
    restore (loop delay) `onException` killThread tid
  where
    -- Poll R's event handlers every millisecond.
    pollInterval = 1000
