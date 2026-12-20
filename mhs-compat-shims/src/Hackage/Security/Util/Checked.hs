module Hackage.Security.Util.Checked (catchChecked) where

import Control.Exception (Exception, catch)

catchChecked :: Exception e => IO a -> (e -> IO a) -> IO a
catchChecked = catch
