module Main where

import Criterion.Main
import Syntax.Core
import qualified Representations.Named as N
import qualified Representations.DeBruijn as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn as CB
import TestCases.Generator

main :: IO ()
main = defaultMain
    