module Syntax.Core where

-- Common type for all representations to convert to/frm
data Term
    = Var String            -- Named variable
    | Lam String Term       -- Lambda abstraction
    | App Term Term         -- Application
    deriving (Eq, Show)

-- Type class for all representations
class TermRep rep where
    -- Core operations
    fromTerm :: Term -> rep
    toTerm :: rep -> Term

    -- benchmarking operations
    substitute :: String -> rep -> rep -> rep
    betaReduce :: rep -> Maybe rep
    alphaEquive :: rep -> rep -> Bool

--