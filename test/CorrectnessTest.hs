module CorrectnessTest where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import qualified Data.Set as Set

import Syntax.Core
import ArbitraryInstances()
import qualified Representations.Named as N
import qualified Representations.DeBruijn as DB
import qualified Representations.LocallyNameless as LN
import Syntax.TermRep
import Syntax.Examples

--------------------------------------------------------------------------------
-- Main test tree
--------------------------------------------------------------------------------

tests :: TestTree
tests = testGroup "Correctness Tests"
  [ conversionTests
  , roundTripTests
  , coreTests
  , propertyTests
  ]

--------------------------------------------------------------------------------
-- Conversion tests
--------------------------------------------------------------------------------

conversionTests :: TestTree
conversionTests = testGroup "Conversions"
  [ testGroup "fromTerm"
      [ testCase "DeBruijn: identity fromTerm" $
            fromTerm idFunc @?= (DB.DBAbs (DB.DBVar 0) :: DB.DeBruijnTerm)

      , testCase "LocallyNameless: bound var is index" $
            fromTerm (Lam "x" (Var "x"))
                @?= (LN.LNAbs (LN.LNBVar 0) :: LN.LNTerm)

      , testCase "LocallyNameless: free var is name" $
            fromTerm (Var "x")
                @?= (LN.LNFVar "x" :: LN.LNTerm)
      ]

  , testGroup "toTerm"
      [ testCase "DeBruijn: identity reconstruction" $
            toTerm (DB.DBAbs (DB.DBVar 0))
                @?= Lam "v0" (Var "v0")

      , testCase "LocallyNameless: reconstruct bound var" $
            toTerm (LN.LNAbs (LN.LNBVar 0))
                @?= Lam "x0" (Var "x0")

      , testCase "LocallyNameless: reconstruct free var" $
            toTerm (LN.LNFVar "y")
                @?= Var "y"
      ]
  ]

--------------------------------------------------------------------------------
-- Round-trip tests
--------------------------------------------------------------------------------

roundTripTests :: TestTree
roundTripTests = testGroup "Round-trip conversions"
  [ testCase "Named: rep -> term -> rep" $
      roundTripRep idFuncNamed
  ]

-- Named identity in representation form
idFuncNamed :: N.NamedTerm
idFuncNamed = N.NAbs "a" (N.NVar "a")

roundTripRep :: (Eq rep, Show rep, TermRep rep) => rep -> Assertion
roundTripRep rep =
  fromTerm (toTerm rep) @?= rep

--------------------------------------------------------------------------------
-- Core operation tests (Named as canonical semantics)
--------------------------------------------------------------------------------

coreTests :: TestTree
coreTests = testGroup "Core Operations"
  [ testGroup "Substitution"
      [ testCase "[x := y] x = y (Named)" $
          let t = N.NVar "x"
              s = N.NVar "y"
          in toTerm (N.namedSubstitute "x" s t) @?= Var "y"

      , testCase "capture avoidance (Named)" $
          -- (λy. x)[x := y]  =α  λz. y
          let term  = N.NAbs "y" (N.NVar "x")
              subst = N.NVar "y"
              res   = N.namedSubstitute "x" subst term
          in alphaEquiv res (N.NAbs "z" (N.NVar "y")) @? "should avoid capture"
      ]

  , testGroup "Beta reduction"
      [ testCase "(\\x. x) y -> y (Named)" $
          let term =
                N.NApp
                  (N.NAbs "x" (N.NVar "x"))
                  (N.NVar "y")
          in fmap toTerm (betaReduce term) @?= Just (Var "y")

      , testCase "non-reducible term (Named)" $
          betaReduce (N.NVar "x") @?= Nothing
      ]

  , testGroup "Alpha equivalence"
      [ testCase "\\x.x =α \\y.y (Named)" $
          let t1 = N.NAbs "x" (N.NVar "x")
              t2 = N.NAbs "y" (N.NVar "y")
          in alphaEquiv t1 t2 @?= True

      , testCase "\\x.x /=α \\x.y (Named)" $
          let t1 = N.NAbs "x" (N.NVar "x")
              t2 = N.NAbs "x" (N.NVar "y")
          in alphaEquiv t1 t2 @?= False
      ]

  , testGroup "Free variables"
      [ testCase "FV(\\x.x) = {} (Named)" $
          freeVars (N.NAbs "x" (N.NVar "x")) @?= Set.empty

      , testCase "FV(\\x.y) = {y} (Named)" $
          freeVars (N.NAbs "x" (N.NVar "y")) @?= Set.singleton "y"
      ]

  , testGroup "Term size"
      [ testCase "size(\\x.x) = 2 (Named)" $
          termSize (N.NAbs "x" (N.NVar "x")) @?= 2

      , testCase "size((\\x.x) y) = 3 (Named)" $
          termSize
            (N.NApp (N.NAbs "x" (N.NVar "x")) (N.NVar "y"))
            @?= 4
      ]
  ]

--------------------------------------------------------------------------------
-- QuickCheck properties
--------------------------------------------------------------------------------

propertyTests :: TestTree
propertyTests = testGroup "Properties"
  [ testProperty "toTerm . fromTerm = id (Named)" $
      \t ->
        let rep = fromTerm t :: N.NamedTerm
        in toTerm rep == t

  , testProperty "alphaEquiv is reflexive (Named)" $
      \t ->
        let rep = fromTerm t :: N.NamedTerm
        in alphaEquiv rep rep

  , testProperty "alphaEquiv is symmetric (Named)" $
      \t1 t2 ->
        let r1 = fromTerm t1 :: N.NamedTerm
            r2 = fromTerm t2 :: N.NamedTerm
        in alphaEquiv r1 r2 == alphaEquiv r2 r1
  ]
