module Main where

import Criterion.Main 
import Criterion.Types (Config(..)) 
import Criterion.Main.Options (defaultConfig) 
import Benchmarks.Suite

main :: IO ()
main = do
    putStrLn "================================"
    putStrLn "  CodeBruijn Benchmark Suite  "
    putStrLn "================================"
    putStrLn "  Representations compared:"
    putStrLn "   - Named"
    putStrLn "   - DeBruijn"
    putStrLn "   - LocallyNameless"
    putStrLn ""
    putStrLn "  Groups:"
    putStrLn "   - Microbenchmarks      (small terms, single steps)"
    putStrLn "   - Macrobenchmarks      (larger terms, full normalisation)"
    putStrLn "   - Pathological cases   (terms designed to stress test representations)"
    putStrLn "   - Random terms         (randomly generated terms)"
    putStrLn "================================"
    defaultMainWith config allBenchmarks
    where
        config = defaultConfig 
            { reportFile = Just "benchmark-report.html" }