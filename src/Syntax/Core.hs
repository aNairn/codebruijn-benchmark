module Syntax.Core where

------------------------------------------------------------
-- | Core lambda calculus syntax
------------------------------------------------------------

-- This is what all terms convert to/from
data Term
    = Var String            -- Named variable
    | Lam String Term       -- Lambda abstraction
    | App Term Term         -- Application
    deriving (Eq, Show)

------------------------------------------------------------
-- | Simple type language (STLC)
------------------------------------------------------------

data Type
    = TVar String
    | TArr Type Type
    deriving (Eq, Show)

-------------------------------------------------------------
-- Type context
------------------------------------------------------------

type Context = [(String, Type)]
