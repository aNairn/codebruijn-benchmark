module Main where

import Criterion.Main
import Benchmarks.Suite

main :: IO ()
main = defaultMain allBenchmarks
