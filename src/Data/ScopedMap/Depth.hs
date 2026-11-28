module Data.ScopedMap.Depth (Depth (..)) where

data Depth = Z | S Depth
