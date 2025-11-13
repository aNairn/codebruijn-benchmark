module CorrectnessTest where

import Test.Tasty
import Test.Tasty.HUnit
import Syntax.Core
import qualified Representations.Named as N
import qualified Representations.DeBruijn as DB
import qualified Representations.LocallyNameless as LN

-- Main test tree
tests :: TestTree
tests = testGroup "Correctness Tests"
    [ conversionTests
    ]


-- Test conversion to/from
conversionTests :: TestTree
conversionTests = testGroup "Conversions"
    [ testCase "Named: identity roundtrip" $
        toTerm(fromTerm idFunc :: N.NamedTerm) @?= idFunc

    , testCase "DeBruijn: identity structure" $
        fromTerm idFunc @?= (DB.DBAbs (DB.DBVar 0) :: DB.DeBruijnTerm)

    , testCase "LocallyNameless: bound var is index" $
        fromTerm (Lam "x" (Var "x")) @?= (LN.LNAbs (LN.LNBVar 0) :: LN.LNTerm)

    , testCase "LocallyNameless: free var is name" $
        fromTerm (Var "x") @?= (LN.LNFVar "x" :: LN.LNTerm)
    ]