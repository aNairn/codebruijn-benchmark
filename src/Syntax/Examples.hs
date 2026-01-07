module Syntax.Examples where

import Syntax.Core

------------------------------------------------------------
-- | Standard lambda calculus examples
------------------------------------------------------------

idFunc :: Term
idFunc = Lam "a" (Var "a")

constFunc :: Term
constFunc = Lam "x" (Lam "y" (Var "x"))

combK :: Term
combK = constFunc
