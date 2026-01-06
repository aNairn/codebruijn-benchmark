{-# OPTIONS_GHC -Wno-orphans #-}
module ArbitraryInstances where

import Test.Tasty.QuickCheck
import Syntax.Core

instance Arbitrary Term where
  arbitrary = sized genTerm

genTerm :: Int -> Gen Term
genTerm 0 = Var <$> elements ["x","y","z"]
genTerm n = oneof
  [ Var <$> elements ["x","y","z"]
  , Lam <$> elements ["x","y","z"] <*> genTerm (n - 1)
  , App <$> genTerm (n `div` 2) <*> genTerm (n `div` 2)
  ]