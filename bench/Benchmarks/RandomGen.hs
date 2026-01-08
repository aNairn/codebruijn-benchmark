module Benchmarks.RandomGen where

import Syntax.Core
import Test.QuickCheck
import Test.QuickCheck.Random (mkQCGen)
import Test.QuickCheck.Gen (unGen)

-- | Sized random term generator.
genTermSized :: Int -> Gen Term
genTermSized 0 =
  oneof
    [ Var <$> elements ["x", "y", "z", "f", "g"]
    ]
genTermSized n = oneof
  [ Var <$> elements ["x", "y", "z", "f", "g"]
  , Lam <$> elements ["x", "y", "z"]
        <*> genTermSized (n - 1)
  , App <$> genTermSized (n `div` 2)
        <*> genTermSized (n `div` 2)
  ]

genSmallTerm :: Gen Term
genSmallTerm = genTermSized 4

genMediumTerm :: Gen Term
genMediumTerm = genTermSized 8

-- | Deterministically sample a list of terms for benchmarking.
sampleTerms :: Int -> Int -> [Term]
sampleTerms seed n =
  let g = mkQCGen seed
  in [ unGen genMediumTerm g size | size <- [0..n-1] ]

