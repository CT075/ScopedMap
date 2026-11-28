module Data.ScopedMap (T (..)) where

import Data.Kind (Type)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Monoid (First (..))
import Data.ScopedMap.Class (Depth (..), IScopedMap (..))

data T :: Type -> Type -> Depth -> Type where
  Flat :: Map k v -> T k v Z
  Atop :: Map k v -> T k v n -> T k v (S n)

-- A key bound in several open scopes resolves to the innermost one, which is
-- `First`'s `<>` and not `v`'s, so the stored type is the only thing `v` can be.
instance (Ord k) => IScopedMap k (First v) (T k v) where
  empty = Flat Map.empty

  put _ (First Nothing) m = m
  put k (First (Just x)) m = onTop (Map.insert k x) m

  enter = Atop Map.empty

  leave (Atop _ m) = m

  get k = \case
    Flat m -> First (Map.lookup k m)
    Atop m rest -> First (Map.lookup k m) <> get k rest

onTop :: (Map k v -> Map k v) -> T k v n -> T k v n
onTop f = \case
  Flat m -> Flat (f m)
  Atop m rest -> Atop (f m) rest
