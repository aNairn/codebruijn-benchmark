module Benchmarks.Macro where

import Criterion.Main
import Syntax.Core
import Benchmarks.Common
import Utils.NFDataInstances ()

-- Example macro terms
church :: Int -> Term
church n =
  Lam "f" (Lam "x" (iterate (\t -> App (Var "f") t) (Var "x") !! n))

churchAdd :: Term
churchAdd =
  Lam "m" (Lam "n" (Lam "f" (Lam "x"
    (App (App (Var "m") (Var "f"))
         (App (App (Var "n") (Var "f")) (Var "x"))))))

macroBenchmarks :: Benchmark
macroBenchmarks =
  bgroup "Macro"
    [ benchmarkAllReps "Normalise (church 10)" (church 10) normalisationBundles
    , benchmarkAllReps "Normalise (church 20)" (church 20) normalisationBundles
    , benchmarkAllReps "Normalise (churchAdd 5 5)"
        (App (App churchAdd (church 5)) (church 5))
        normalisationBundles
    ]
