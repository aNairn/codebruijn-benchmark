module Benchmarks.Pathological where

import Criterion.Main
import Syntax.Core
import Benchmarks.Common
import Utils.NFDataInstances ()

-- Ω = (λx. x x) (λx. x x)
omega :: Term
omega = App w w
  where w = Lam "x" (App (Var "x") (Var "x"))

-- Deep left-nested lambdas
leftNested :: Int -> Term
leftNested n = foldl1 App (replicate n (Lam "x" (Var "x")))

pathologicalBenchmarks :: Benchmark
pathologicalBenchmarks =
  bgroup "Pathological"
    [ benchmarkAllReps "Beta-step Ω" omega betaStepBundles
    , benchmarkAllReps "Normalise left-nested 200" (leftNested 200) normalisationBundles
    ]
