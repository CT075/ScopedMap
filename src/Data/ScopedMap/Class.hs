{-# LANGUAGE KindSignatures #-}

-- | The scoped-map interface, kept separate from any implementation so that the
-- law suite can be run against all of them. `Data.ScopedMap.Initial` is one
-- instance; the test package carries several more, including deliberately wrong
-- ones used as negative controls.
--
-- `Depth` is re-exported so that an instance needs only this one import.
module Data.ScopedMap.Class (Depth (..), ScopedMap (..)) where

import Data.Kind (Type)
import Data.ScopedMap.Depth (Depth (..))

class ScopedMap (t :: Type -> Type -> Depth -> Type) where
  empty :: t k v Z
  put :: k -> v -> t k v n -> t k v n
  enter :: t k v n -> t k v (S n)
  leave :: t k v (S n) -> t k v n
  get :: (Eq k, Monoid v) => k -> t k v n -> v
