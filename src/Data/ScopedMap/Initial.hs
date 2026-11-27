{-# LANGUAGE StandaloneDeriving #-}

module Data.ScopedMap.Initial where

import Data.Kind (Type)
import Data.ScopedMap.Depth (Depth (..))

data T :: Type -> Type -> Depth -> Type where
  Empty :: T k v Z
  Put :: k -> v -> T k v n -> T k v n
  Enter :: T k v n -> T k v (S n)

deriving instance (Show k, Show v) => Show (T k v n)

-- Laws:
--
--   get k empty = mempty
--   get k (put k v m) = v <> get k m
--   get k (put k' v m) = get k m     -- k /= k'
--   leave (enter m) = m
--   leave (put k v m) = leave m
--   get k (enter m) = get k m
--
-- should imply
--   put k v (put k v' m) = put k (v <> v') m
--   put k v (put k' v' m) = put k' v' (put k v m)
--   put k mempty m = m

empty :: T k v Z
empty = Empty

put :: k -> v -> T k v n -> T k v n
put = Put

enter :: T k v n -> T k v (S n)
enter = Enter

leave :: T k v (S n) -> T k v n
leave (Put _ _ m) = leave m
leave (Enter m) = m

get :: (Eq k, Monoid v) => k -> T k v n -> v
get _ Empty = mempty
get k (Put k' v m) = if k == k' then v <> get k m else get k m
get k (Enter m) = get k m
