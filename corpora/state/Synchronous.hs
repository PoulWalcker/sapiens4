module Synchronous (trySynchronous) where
import Control.Exception (SomeAsyncException, SomeException, fromException, tryJust)

trySynchronous :: IO a -> IO (Either SomeException a)
trySynchronous = tryJust $ \problem -> case fromException problem :: Maybe SomeAsyncException of
 Just _ -> Nothing
 Nothing -> Just problem
