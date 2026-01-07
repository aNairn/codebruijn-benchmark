{-# OPTIONS_GHC -Wno-unused-matches #-}
module Representations.DeBruijn where

import Syntax.Core
import Syntax.TermRep
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

data DeBruijnTerm
    = DBVar Int         -- bound variable (De Bruijn index)
    | DBFree String     -- free variable (by name)
    | DBAbs DeBruijnTerm
    | DBApp DeBruijnTerm DeBruijnTerm
    deriving (Eq, Show)

instance TermRep DeBruijnTerm where
    fromTerm    = deBruijnFromTerm
    toTerm      = deBruijnToTerm
    substitute  = substDBFVar     -- free-variable substitution
    betaReduce  = betaDB
    alphaEquiv  = alphaDB
    freeVars    = freeVarsDB
    termSize    = termSizeDB

------------------------------------------------------------
-- Example
------------------------------------------------------------

idFuncDeBruijn :: DeBruijnTerm
idFuncDeBruijn = DBAbs (DBVar 0)

------------------------------------------------------------
-- Conversions
------------------------------------------------------------

deBruijnFromTerm :: Term -> DeBruijnTerm
deBruijnFromTerm = fromTermWith Map.empty
  where
    -- env maps bound variable names to their De Bruijn index
    fromTermWith :: Map.Map String Int -> Term -> DeBruijnTerm
    fromTermWith env (Var x) =
        case Map.lookup x env of
            Just i  -> DBVar i          -- bound variable
            Nothing -> DBFree x         -- free variable
    fromTermWith env (Lam x body) =
        -- New binder at index 0; all existing indices shift by +1
        let env' = Map.insert x 0 (Map.map (+1) env)
        in DBAbs (fromTermWith env' body)
    fromTermWith env (App t1 t2) =
        DBApp (fromTermWith env t1) (fromTermWith env t2)

deBruijnToTerm :: DeBruijnTerm -> Term
deBruijnToTerm = toTermWith []
  where
    -- ctx is a stack of bound variable names, head = index 0
    toTermWith :: [String] -> DeBruijnTerm -> Term
    toTermWith _   (DBFree x) = Var x
    toTermWith ctx (DBVar k) =
        case drop k ctx of
            (x:_) -> Var x
            []    -> error "De Bruijn index out of bounds"
    toTermWith ctx (DBAbs body) =
        let x = "v" ++ show (length ctx)  -- generate a fresh-ish name
        in Lam x (toTermWith (x:ctx) body)
    toTermWith ctx (DBApp t1 t2) =
        App (toTermWith ctx t1) (toTermWith ctx t2)

------------------------------------------------------------
-- Shifting (for bound variables)
------------------------------------------------------------

-- shift d c t: shift indices ≥ c by d
shift :: Int -> Int -> DeBruijnTerm -> DeBruijnTerm
shift d c (DBVar k)
    | k < c     = DBVar k
    | otherwise = DBVar (k + d)
shift _ _ (DBFree x) = DBFree x
shift d c (DBAbs body) =
    DBAbs (shift d (c + 1) body)
shift d c (DBApp t1 t2) =
    DBApp (shift d c t1) (shift d c t2)

------------------------------------------------------------
-- Substitution for BOUND indices (used by β-reduction)
------------------------------------------------------------

-- [j -> s] t  replaces bound index j with term s
substDB :: Int -> DeBruijnTerm -> DeBruijnTerm -> DeBruijnTerm
substDB j s (DBVar k)
    | k == j    = s
    | otherwise = DBVar k
substDB _ _ (DBFree x) =
    DBFree x
substDB j s (DBAbs body) =
    DBAbs (substDB (j + 1) (shift 1 0 s) body)
substDB j s (DBApp t1 t2) =
    DBApp (substDB j s t1) (substDB j s t2)

------------------------------------------------------------
-- Substitution for FREE variables (required by TermRep)
------------------------------------------------------------

-- Substitute free variable x by s: [x := s] t
substDBFVar :: String -> DeBruijnTerm -> DeBruijnTerm -> DeBruijnTerm
substDBFVar x s (DBVar k) = DBVar k
substDBFVar x s (DBFree y)
    | x == y    = s
    | otherwise = DBFree y
substDBFVar x s (DBAbs body) =
    DBAbs (substDBFVar x s body)
substDBFVar x s (DBApp t1 t2) =
    DBApp (substDBFVar x s t1) (substDBFVar x s t2)

------------------------------------------------------------
-- β-reduction (TAPL-style)
------------------------------------------------------------

betaDB :: DeBruijnTerm -> Maybe DeBruijnTerm
betaDB (DBApp (DBAbs body) arg) =
    -- β-redex: (λ. body) arg
    let arg'  = shift 1 0 arg
        body' = substDB 0 arg' body
    in Just (shift (-1) 0 body')

betaDB (DBApp t1 t2) =
    case betaDB t1 of
        Just t1' -> Just (DBApp t1' t2)
        Nothing  -> DBApp t1 <$> betaDB t2

betaDB (DBAbs body) =
    DBAbs <$> betaDB body

betaDB _ = Nothing

------------------------------------------------------------
-- α-equivalence
------------------------------------------------------------

-- De Bruijn indices already quotient by α; free vars must match by name.
alphaDB :: DeBruijnTerm -> DeBruijnTerm -> Bool
alphaDB = (==)

------------------------------------------------------------
-- Free variables
------------------------------------------------------------

freeVarsDB :: DeBruijnTerm -> Set.Set String
freeVarsDB (DBVar _)     = Set.empty
freeVarsDB (DBFree x)    = Set.singleton x
freeVarsDB (DBAbs body)  = freeVarsDB body
freeVarsDB (DBApp t1 t2) = freeVarsDB t1 `Set.union` freeVarsDB t2

------------------------------------------------------------
-- Term size
------------------------------------------------------------

termSizeDB :: DeBruijnTerm -> Int
termSizeDB (DBVar _)     = 1
termSizeDB (DBFree _)    = 1
termSizeDB (DBAbs body)  = 1 + termSizeDB body
termSizeDB (DBApp t1 t2) = 1 + termSizeDB t1 + termSizeDB t2
