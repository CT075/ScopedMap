module Main (main) where

import Data.Proxy (Proxy (..))
import Data.ScopedMap.Class
import Data.ScopedMap.Initial (T (..))
import Data.ScopedMap.Initial qualified as I
import Test.QuickCheck
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.QuickCheck (testProperty)

instance ScopedMap T where
  empty = I.empty
  put = I.put
  enter = I.enter
  leave = I.leave
  get = I.get

interp :: (ScopedMap t) => T k v n -> t k v n
interp Empty = empty
interp (Put k v m) = put k v (interp m)
interp (Enter m) = enter (interp m)

at :: forall t. (ScopedMap t) => T K V Two -> t K V Two
at = interp

newtype K = K Int
  deriving newtype (Eq, Ord, Show)

instance Arbitrary K where
  arbitrary = K <$> chooseInt (0, 4)
  shrink (K n) = K <$> shrink n

type V = [Int]

type Two = S (S Z)

instance (Arbitrary k, Arbitrary v) => Arbitrary (T k v Z) where
  arbitrary = sized go
    where
      go sz
        | sz <= 0 = pure Empty
        | otherwise =
            oneof [pure Empty, Put <$> arbitrary <*> arbitrary <*> go (sz - 1)]

  shrink Empty = []
  shrink (Put k v m) = m : [Put k' v' m' | (k', v', m') <- shrink (k, v, m)]

-- At depth `S n` there is no `Empty`, so `Enter` is the only base case.
instance (Arbitrary k, Arbitrary v, Arbitrary (T k v n)) => Arbitrary (T k v (S n)) where
  arbitrary = sized go
    where
      go sz
        | sz <= 0 = Enter <$> arbitrary
        | otherwise =
            oneof [Enter <$> arbitrary, Put <$> arbitrary <*> arbitrary <*> go (sz - 1)]

  shrink (Enter m) = Enter <$> shrink m
  shrink (Put k v m) = m : [Put k' v' m' | (k', v', m') <- shrink (k, v, m)]

keyspace :: [K]
keyspace = map K [0 .. 4]

sameObs :: (ScopedMap t) => t K V n -> t K V n -> Property
sameObs x y = map (`get` x) keyspace === map (`get` y) keyspace

data Law = A1 | A2 | A3 | A4 | A5 | A6 | T1 | T2 | T3 | T4 | T5
  deriving stock (Show, Enum, Bounded)

describe :: Law -> String
describe = \case
  A1 -> "get k empty = mempty"
  A2 -> "get k (put k v m) = v <> get k m"
  A3 -> "k /= k' ==> get k (put k' v m) = get k m"
  A4 -> "get k (enter m) = get k m"
  A5 -> "leave (enter m) = m"
  A6 -> "leave (put k v m) = leave m"
  T1 -> "put k v (put k v' m) = put k (v <> v') m"
  T2 -> "k /= k' ==> put k v (put k' v' m) = put k' v' (put k v m)"
  T3 -> "put k mempty m = m"
  T4 -> "leave (put k v (enter m)) = m"
  T5 -> "get k (enter (put k' v m)) = get k (put k' v (enter m))"

law :: forall t. (ScopedMap t) => Proxy t -> Law -> Property
law _ = \case
  A1 -> property $ \k ->
    get k (empty :: t K V Z) === (mempty :: V)
  A2 -> property $ \k (v :: V) m ->
    get k (put k v (at @t m)) === v <> get k (at @t m)
  A3 -> property $ \k k' (v :: V) m ->
    k /= k' ==> get k (put k' v (at @t m)) === get k (at @t m)
  A4 -> property $ \(k :: K) m ->
    get k (enter (at @t m)) === get k (at @t m)
  A5 -> property $ \m ->
    sameObs (leave (enter (at @t m))) (at @t m)
  A6 -> property $ \(k :: K) (v :: V) m ->
    sameObs (leave (put k v (at @t m))) (leave (at @t m))
  T1 -> property $ \(k :: K) (v :: V) v' m ->
    sameObs (put k v (put k v' (at @t m))) (put k (v <> v') (at @t m))
  T2 -> property $ \(k :: K) k' (v :: V) v' m ->
    k /= k' ==>
      sameObs (put k v (put k' v' (at @t m))) (put k' v' (put k v (at @t m)))
  T3 -> property $ \(k :: K) m ->
    sameObs (put k (mempty :: V) (at @t m)) (at @t m)
  T4 -> property $ \(k :: K) (v :: V) m ->
    sameObs (leave (put k v (enter (at @t m)))) (at @t m)
  T5 -> property $ \(k :: K) k' (v :: V) m ->
    get k (enter (put k' v (at @t m))) === get k (put k' v (enter (at @t m)))

conforms :: (ScopedMap t) => String -> Proxy t -> TestTree
conforms name p =
  testGroup
    name
    [ testProperty (show l ++ "  " ++ describe l) (law p l)
    | l <- [minBound .. maxBound]
    ]

main :: IO ()
main =
  defaultMain $
    testGroup
      "ScopedMap laws"
      [conforms "Initial.T" (Proxy @T)]
