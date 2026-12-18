{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
module MCP.Client.Process (stopChild) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (unless, void)
import System.IO (Handle, hClose)
import System.IO.Error (catchIOError, isResourceVanishedError)
import System.Process
#ifndef mingw32_HOST_OS
import Control.Exception (uninterruptibleMask_)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals
#endif

-- Poll rather than blocking a non-threaded RTS in waitForProcess.
waitUntil :: Int -> IO Bool -> IO Bool
waitUntil n done = do
  exited <- done
  if exited || n == 0 then pure exited
  else threadDelay 20000 >> waitUntil (n-1) done

stopChild :: Handle -> ProcessHandle -> IO ()
stopChild input ph = do
  let close = catchIOError (hClose input) $ \e ->
        unless (isResourceVanishedError e) (ioError e)
      exited = maybe False (const True) <$> getProcessExitCode ph
#ifdef mingw32_HOST_OS
  close `finally` do
    done <- waitUntil 50 exited
    unless done (terminateProcess ph)
    void (waitForProcess ph)
#else
  -- Capture the process group before polling can reap its leader. Wrappers
  -- may exit on EOF while leaving descendants holding the protocol pipes.
  group <- getPid ph
  let signal sig = case group of
        Nothing -> pure False
        Just pid -> catchIOError (signalProcessGroup sig pid >> pure True) $ \e ->
          if isDoesNotExistError e then pure False else ioError e
      finished = do
        done <- exited
        if done then not <$> signal nullSignal else pure False
  close `finally` do
    -- Only mask the bounded escalation. Never mask the final wait.
    uninterruptibleMask_ $ do
      done <- waitUntil 50 finished
      unless done $ do
        void (signal sigTERM)
        terminated <- waitUntil 25 finished
        unless terminated (void (signal sigKILL))
    void (waitForProcess ph)
#endif
