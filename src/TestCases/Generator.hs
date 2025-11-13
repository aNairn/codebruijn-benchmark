module TestCases.Generator where

import Syntax.Core

-- Gen deeply nested terms form stress testing
deeplyNested :: Int -> Term
deeplyNested 0 = Var "x"
deeplyNested n = Lam ("x" ++ show n)(deeplyNested(n-1))

-- | Get all test sizes
testSizes :: [Int]
testSizes = [5, 10, 20, 50, 100]