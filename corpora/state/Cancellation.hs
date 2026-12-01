module Cancellation (Cancellation, newCancellation, signalCancel, isCancelled, awaitCancelled) where
import Control.Concurrent.STM

newtype Cancellation = Cancellation (TVar Bool)

newCancellation :: STM Cancellation
newCancellation = Cancellation <$> newTVar False

signalCancel :: Cancellation -> STM ()
signalCancel (Cancellation flag) = writeTVar flag True

isCancelled :: Cancellation -> STM Bool
isCancelled (Cancellation flag) = readTVar flag

awaitCancelled :: Cancellation -> STM ()
awaitCancelled (Cancellation flag) = readTVar flag >>= check
