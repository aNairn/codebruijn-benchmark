{-# OPTIONS_GHC -Wno-type-defaults #-}
module Benchmarks.RandomTerms where

import Criterion.Main
import Benchmarks.Common
import Benchmarks.RandomGen
import Utils.NFDataInstances ()

randomBenchmarks :: Benchmark
randomBenchmarks =
  let terms = sampleTerms 42 50  -- 50 medium terms, deterministic
  in bgroup "Random normalisation"
       [ benchmarkAllReps ("nf term " ++ show i) t normalisationBundles
       | (i, t) <- zip [1..] terms
       ]
