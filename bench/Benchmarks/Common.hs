module Benchmarks.Common where

import Criterion.Main
import Syntax.Core
import Syntax.TermRep
import qualified Representations.Named            as N
import qualified Representations.DeBruijn        as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn      as CD
import Operations.AlphaEquiv
import Operations.Substitution
import Operations.Reduction
import Operations.Normalisation
import Control.DeepSeq
import Utils.NFDataInstances ()

------------------------------------------------------------
-- | A representation bundle: name + operation specialized to that rep.
------------------------------------------------------------
data RepBundle a = RepBundle
  { repName :: String
  , repOp   :: Term -> a
  }

------------------------------------------------------------
-- | Benchmark a single representation.
------------------------------------------------------------
benchmarkRep :: NFData a => String -> (Term -> a) -> Term -> Benchmark
benchmarkRep label op t = bench label (whnf op t)

------------------------------------------------------------
-- | Benchmark all representations for a given operation.
------------------------------------------------------------
benchmarkAllReps
  :: NFData a
  => String          -- ^ group name
  -> Term            -- ^ test term
  -> [RepBundle a]   -- ^ representation bundles
  -> Benchmark
benchmarkAllReps groupName t bundles =
  bgroup groupName
    [ benchmarkRep (repName b) (repOp b) t
    | b <- bundles
    ]

------------------------------------------------------------
-- | Bundles for alpha-equivalence
------------------------------------------------------------
alphaBundles :: Term -> [RepBundle Bool]
alphaBundles rhs =
  [ RepBundle "Named"
      (\t -> alphaEquivVia (fromTerm :: Term -> N.NamedTerm) t rhs)

  , RepBundle "DeBruijn"
      (\t -> alphaEquivVia (fromTerm :: Term -> DB.DeBruijnTerm) t rhs)

  , RepBundle "LocallyNameless"
      (\t -> alphaEquivVia (fromTerm :: Term -> LN.LNTerm) t rhs)

  , RepBundle "CoDeBruijn"
      (\t -> alphaEquivVia (fromTerm :: Term -> CD.CoDeBruijnTerm) t rhs)
  ]

------------------------------------------------------------
-- | Bundles for substitution
------------------------------------------------------------
substitutionBundles :: [RepBundle Term]
substitutionBundles =
  [ RepBundle "Named"
      (\t -> substituteVia (fromTerm :: Term -> N.NamedTerm) "x" (Var "y") t)
  , RepBundle "DeBruijn"
      (\t -> substituteVia (fromTerm :: Term -> DB.DeBruijnTerm) "x" (Var "y") t)
  , RepBundle "LocallyNameless"
      (\t -> substituteVia (fromTerm :: Term -> LN.LNTerm) "x" (Var "y") t)
  , RepBundle "CoDeBruijn"
      (\t -> substituteVia (fromTerm :: Term -> CD.CoDeBruijnTerm) "x" (Var "y") t)
  ]

------------------------------------------------------------
-- | Bundles for beta-step
------------------------------------------------------------
betaStepBundles :: [RepBundle (Maybe Term)]
betaStepBundles =
  [ RepBundle "Named"
      (betaStepVia (fromTerm :: Term -> N.NamedTerm))
  , RepBundle "DeBruijn"
      (betaStepVia (fromTerm :: Term -> DB.DeBruijnTerm))
  , RepBundle "LocallyNameless"
      (betaStepVia (fromTerm :: Term -> LN.LNTerm))
  , RepBundle "CoDeBruijn"
      (betaStepVia (fromTerm :: Term -> CD.CoDeBruijnTerm))
  ]

------------------------------------------------------------
-- | Bundles for normalisation
------------------------------------------------------------
normalisationBundles :: [RepBundle Term]
normalisationBundles =
  [ RepBundle "Named"
      (betaNormalFormVia (fromTerm :: Term -> N.NamedTerm))
  , RepBundle "DeBruijn"
      (betaNormalFormVia (fromTerm :: Term -> DB.DeBruijnTerm))
  , RepBundle "LocallyNameless"
      (betaNormalFormVia (fromTerm :: Term -> LN.LNTerm))
  , RepBundle "CoDeBruijn"
      (betaNormalFormVia (fromTerm :: Term -> CD.CoDeBruijnTerm))
  ]
