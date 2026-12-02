module Control.Exception.Safe (bracket, try) where

import Control.Exception (Exception, SomeAsyncException, bracket, fromException, throwIO)
import qualified Control.Exception as Exception

-- Async exceptions must continue to propagate through a safe catch.
try :: Exception e => IO a -> IO (Either e a)
try action = do
  result <- Exception.try action
  case result of
    Right value -> pure (Right value)
    Left exception -> case fromException exception :: Maybe SomeAsyncException of
      Just _ -> throwIO exception
      Nothing -> case fromException exception of
        Just matched -> pure (Left matched)
        Nothing -> throwIO exception
