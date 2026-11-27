module Main (main) where

import Data.ScopedMap (ScopedMap)
import Data.ScopedMap qualified as SM
import QuickSpec
import Test.QuickCheck (Arbitrary (..), Gen, listOf, oneof)

instance Arbitrary (ScopedMap Int Int) where
  arbitrary = foldr ($) SM.empty <$> listOf op
    where
      op :: Gen (ScopedMap Int Int -> ScopedMap Int Int)
      op = oneof [SM.insert <$> arbitrary <*> arbitrary, pure SM.enter, pure SM.exit]

main :: IO ()
main =
  quickSpec
    [ monoType (Proxy @(ScopedMap Int Int))
    , con "empty" (SM.empty :: ScopedMap Int Int)
    , con "insert" (SM.insert :: Int -> Int -> ScopedMap Int Int -> ScopedMap Int Int)
    , con "lookup" (SM.lookup :: Int -> ScopedMap Int Int -> Maybe Int)
    , con "enter" (SM.enter :: ScopedMap Int Int -> ScopedMap Int Int)
    , con "exit" (SM.exit :: ScopedMap Int Int -> ScopedMap Int Int)
    , con "Just" (Just :: Int -> Maybe Int)
    , con "Nothing" (Nothing :: Maybe Int)
    ]
