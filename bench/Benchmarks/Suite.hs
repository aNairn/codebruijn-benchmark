module Benchmarks.Suite where

import Criterion.Main
import Benchmarks.Micro
import Benchmarks.Macro
import Benchmarks.Pathological
import Benchmarks.RandomTerms

allBenchmarks :: [Benchmark]
allBenchmarks =
  [ microBenchmarks
  , macroBenchmarks
  , pathologicalBenchmarks
  , randomBenchmarks
  ]
