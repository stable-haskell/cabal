module Distribution.Compat.CreatePipe
  {-# DEPRECATED "Use System.Process from package process directly" #-}
  (createPipe) where

-- | Uniformly re-export 'Distribution.Compat.Process.createPipe'.
-- Under @__MHS__@ that definition deliberately rejects 'CreatePipe':
-- MHS 'Handle's cannot be built on top of file descriptors and
-- temporary files cannot emulate blocking pipes, so capture paths
-- own the stage\/spawn\/wait\/read order instead.
import Distribution.Compat.Process (createPipe)
