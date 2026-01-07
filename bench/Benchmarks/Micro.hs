module Benchmarks.Micro where

import Criterion.Main
import Syntax.Core
import Syntax.Examples
import Benchmarks.Common
import Utils.NFDataInstances ()

microBenchmarks :: Benchmark
microBenchmarks =
  bgroup "Micro"
    [ benchmarkAllReps "AlphaEquiv (id vs id)"
        idFunc
        (alphaBundles (Lam "y" (Var "y")))
    , benchmarkAllReps "Substitution [x:=y] id" idFunc substitutionBundles
    , benchmarkAllReps "Beta-step (id y)" (App idFunc (Var "y")) betaStepBundles
    , benchmarkAllReps "Normalisation (id y)" (App idFunc (Var "y")) normalisationBundles
    ]
