{-# LANGUAGE FunctionalDependencies #-}

module Data.ScopedMap.Class (Depth (..), IScopedMap (..)) where

import Data.Kind (Type)
import Data.ScopedMap.Depth (Depth (..))

-- Scoped maps over keys [k], observed as the monoid [v] at depth [t].
--
-- [v] is a parameter of the class rather than an argument of [t] so that a
-- representation can report something other than what it stores: a
-- `Map k v`-backed `T k v` is an `IScopedMap k (First v)`, because looking up a
-- shadowed key there yields the innermost binding and nothing else. The fundep
-- is what lets `empty` and `enter` mention neither [k] nor [v].
class
  (Eq k, Monoid v) =>
  IScopedMap
    (k :: Type)
    (v :: Type)
    (t :: Depth -> Type)
    | t -> k v
  where
  empty :: t Z
  put :: k -> v -> t n -> t n
  enter :: t n -> t (S n)
  leave :: t (S n) -> t n
  get :: k -> t n -> v
