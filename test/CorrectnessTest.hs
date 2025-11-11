module CorrectnessTest where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import GHC.Syntax.Core
import qualified Representations.Named as N
import qualified Representations.DeBruijn as DB
import qualified Representations.LocallyNameless as LN

-- Main test tree
tests :: TestTree
tests = testGroup "Correctness Tests"
    [ conversionTests
    , substitutionTests
    , reductionTests
    , equivalenceTests
    , propertyTests
    ]

-- Test conversion to/from
conversionTests :: TestTree
conversionTests = testGroup "Conversions"
    [ testCase "named: identity roundtrip" $
        toTerm(fromTerm idFunc :: N.Term) @?= idFunc

    , testCase "debruijn: identity roundtrip" $
          toTerm (fromTerm idFunc :: DB.Term) @?= idFunc

    , testCase "locally-nameless: K combinator" $
          toTerm (fromTerm combK :: LN.Term) @?= combK
    ]

-- Test substitution
substitutionTests :: TestTree
substitutionTests = testGroup "Substitution"