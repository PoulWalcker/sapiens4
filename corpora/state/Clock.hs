module Clock (Clock, start, stop, subscribe, after, within) where
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Monad
import GHC.Clock

data Clock = Clock (TChan Integer) (Async ())

periodNanos :: Integer
periodNanos = 500000000

start :: IO Clock
start = do
 ticks <- newBroadcastTChanIO
 origin <- toInteger <$> getMonotonicTimeNSec
 worker <- async $ let loop due count = do
                        now <- toInteger <$> getMonotonicTimeNSec
                        when (now < due) (threadDelay (fromInteger ((due-now) `div` 1000)))
                        atomically (writeTChan ticks count)
                        next <- toInteger <$> getMonotonicTimeNSec
                        let elapsed = max 1 ((next-due) `div` periodNanos+1)
                        loop (due+elapsed*periodNanos) (count+elapsed)
                   in loop (origin+periodNanos) 1
 pure (Clock ticks worker)

stop :: Clock -> IO ()
stop (Clock _ worker) = cancel worker

subscribe :: Clock -> (Integer -> IO ()) -> IO (Async ())
subscribe (Clock ticks _) action = do
 channel <- atomically (dupTChan ticks)
 async $ forever $ do
  tick <- atomically $ do
   first <- readTChan channel
   let latest n = tryReadTChan channel >>= maybe (pure n) latest
   latest first
  action tick

after :: Clock -> Integer -> IO ()
after (Clock ticks _) count = do
 channel <- atomically (dupTChan ticks)
 first <- atomically (readTChan channel)
 let wait = do
      tick <- atomically (readTChan channel)
      when (tick < first + count - 1) wait
 when (count > 1) wait

within :: Clock -> Integer -> IO a -> IO (Maybe a)
within clock count action = either (const Nothing) Just <$> race (after clock count) action
