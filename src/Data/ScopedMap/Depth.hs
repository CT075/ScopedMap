-- | The nesting-depth index, on its own so that an implementation can take it
-- without taking the interface and the interface can take it without naming an
-- implementation.
module Data.ScopedMap.Depth (Depth (..)) where

-- | Tracked in the type so that `leave` cannot be applied to a map with no open
-- scope.
data Depth = Z | S Depth
