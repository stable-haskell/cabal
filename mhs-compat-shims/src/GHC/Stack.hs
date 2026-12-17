module GHC.Stack (CallStack, HasCallStack, callStack, prettyCallStack, withFrozenCallStack) where

data CallStack = EmptyCallStack
  deriving (Show)

class HasCallStack
instance HasCallStack

callStack :: CallStack
callStack = EmptyCallStack

prettyCallStack :: CallStack -> String
prettyCallStack _ = ""

withFrozenCallStack :: a -> a
withFrozenCallStack = id
