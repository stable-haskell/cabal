{-# LANGUAGE EmptyCase #-}

module System.Semaphore
  ( SemaphoreIdentifier
  , SemaphoreProtocolVersion (..)
  , ClientSemaphore
  , freshSemaphore
  , serverClientSemaphore
  , clientSemaphoreName
  , semaphoreIdentifier
  , waitOnSemaphore
  , releaseSemaphoreToken
  , destroyServerSemaphore
  , semaphoreVersion
  , versionsAreCompatible
  ) where

type SemaphoreIdentifier = String

newtype SemaphoreProtocolVersion = SemaphoreProtocolVersion
  { getSemaphoreProtocolVersion :: Int
  }
  deriving (Eq)

data SemaphoreName

semaphoreIdentifier :: SemaphoreName -> SemaphoreIdentifier
semaphoreIdentifier name = case name of {}

data ClientSemaphore
data ServerSemaphore
data SemaphoreToken

-- The MicroHs runtime cannot participate in GHC's jobserver protocol.
-- Cabal uses its normal local job limit when semaphore creation fails.
freshSemaphore :: String -> Int -> IO (Either String ServerSemaphore)
freshSemaphore _ _ = pure (Left "GHC jobserver semaphores are unavailable on MicroHs")

serverClientSemaphore :: ServerSemaphore -> ClientSemaphore
serverClientSemaphore server = case server of {}

clientSemaphoreName :: ClientSemaphore -> SemaphoreName
clientSemaphoreName client = case client of {}

waitOnSemaphore :: ClientSemaphore -> IO SemaphoreToken
waitOnSemaphore client = case client of {}

releaseSemaphoreToken :: SemaphoreToken -> IO ()
releaseSemaphoreToken token = case token of {}

destroyServerSemaphore :: ServerSemaphore -> IO ()
destroyServerSemaphore server = case server of {}

semaphoreVersion :: SemaphoreProtocolVersion
semaphoreVersion = SemaphoreProtocolVersion 0

versionsAreCompatible :: SemaphoreProtocolVersion -> SemaphoreProtocolVersion -> Bool
versionsAreCompatible _ _ = False
