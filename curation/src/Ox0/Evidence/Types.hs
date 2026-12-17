module Ox0.Evidence.Types
  ( Failure (..)
  ) where

data Failure
  = SourceFailure !String
  | VisibilityFailure !String
  | SearchCapacity !Int
  deriving (Eq, Show)
