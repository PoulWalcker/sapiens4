module Clock (Clock, Duration, seconds, milliseconds, start, stop, subscribe, after, nextTick, within, every) where
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Monad
import GHC.Clock

data Clock = Clock (TChan Integer) (Async ())

newtype Duration = Duration Integer

seconds :: Integer -> Duration
seconds n = Duration (n * 1000000000)

milliseconds :: Integer -> Duration
milliseconds n = Duration (n * 1000000)

beats :: Duration -> Integer
beats (Duration nanos) = max 1 ((nanos + periodNanos - 1) `div` periodNanos)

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

after :: Clock -> Duration -> IO ()
after clock = afterBeats clock . beats

nextTick :: Clock -> IO ()
nextTick (Clock ticks _) = atomically (dupTChan ticks) >>= void . atomically . readTChan

every :: Duration -> Integer -> Bool
every duration tick = tick `mod` beats duration == 0

afterBeats :: Clock -> Integer -> IO ()
afterBeats (Clock ticks _) count = do
 channel <- atomically (dupTChan ticks)
 first <- atomically (readTChan channel)
 let wait = do
      tick <- atomically (readTChan channel)
      when (tick < first + count) wait
 wait

within :: Clock -> Duration -> IO a -> IO (Maybe a)
within clock duration action = either (const Nothing) Just <$> race (after clock duration) action
