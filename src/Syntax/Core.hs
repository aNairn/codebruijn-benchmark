module Syntax.Core where

import qualified Data.Set as Set

-- Common term representations
-- This is what all terms convert to/from
data Term
    = Var String            -- Named variable
    | Lam String Term       -- Lambda abstraction
    | App Term Term         -- Application
    deriving (Eq, Show)

-- Type system for lambda calculus
data Type
    = TVar String
    | TArr Type Type
    deriving (Eq, Show)

-- Type context
type Context = [(String, Type)]

-- Common interface
class TermRep rep where
    -- Conversion
    fromTerm :: Term -> rep
    toTerm :: rep -> Term

    -- Core operations
    substitute :: String -> rep -> rep -> rep
    betaReduce :: rep -> Maybe rep
    alphaEquiv :: rep -> rep -> Bool
    
    -- Utilities
    freeVars :: rep -> Set.Set String
    termSize :: rep -> Int

-- Standard lambda calculus examples
idFunc :: Term
idFunc = Lam "a" (Var "a")

constFunc :: Term
constFunc = Lam "x" (Lam "y" (Var "x"))

combK :: Term
combK = constFunc