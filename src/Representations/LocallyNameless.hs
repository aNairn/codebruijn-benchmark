{-# OPTIONS_GHC -Wno-type-defaults #-}
module Representations.LocallyNameless where

import Syntax.Core
import Syntax.TermRep
import qualified Data.Map as Map
import qualified Data.Set as Set

------------------------------------------------------------
-- Locally Nameless representation
------------------------------------------------------------

data LNTerm
    = LNBVar Int        -- bound variable (De Bruijn index)
    | LNFVar String     -- free variable
    | LNAbs LNTerm
    | LNApp LNTerm LNTerm
    deriving (Eq, Show)

------------------------------------------------------------
-- TermRep instance
------------------------------------------------------------

instance TermRep LNTerm where
    fromTerm    = lnFromTerm
    toTerm      = lnToTerm
    substitute  = lnSubstFVar     -- free-variable substitution
    betaReduce  = lnBetaReduce
    alphaEquiv  = lnAlphaEquiv
    freeVars    = lnFreeVars
    termSize    = lnTermSize

------------------------------------------------------------
-- Example
------------------------------------------------------------

idFuncLocallyNameless :: LNTerm
idFuncLocallyNameless = LNAbs (LNBVar 0)

------------------------------------------------------------
-- Conversion FROM terms
------------------------------------------------------------

lnFromTerm :: Term -> LNTerm
lnFromTerm = go Map.empty
  where
    go env (Var x) =
        case Map.lookup x env of
            Just i  -> LNBVar i
            Nothing -> LNFVar x

    go env (Lam x body) =
        LNAbs (go (Map.insert x 0 (Map.map (+1) env)) body)

    go env (App t1 t2) =
        LNApp (go env t1) (go env t2)

------------------------------------------------------------
-- Conversion TO terms
------------------------------------------------------------

lnToTerm :: LNTerm -> Term
lnToTerm = go 0 Map.empty
  where
    go _ env (LNBVar i) =
        case Map.lookup i env of
            Just x  -> Var x
            Nothing -> error ("Unbound index: " ++ show i)

    go _ _ (LNFVar x) = Var x

    go depth env (LNAbs body) =
        let x    = "x" ++ show depth
            env' = Map.insert 0 x (Map.mapKeys (+1) env)
        in Lam x (go (depth + 1) env' body)

    go depth env (LNApp t1 t2) =
        App (go depth env t1) (go depth env t2)

------------------------------------------------------------
-- Shifting (for bound variables)
------------------------------------------------------------

lnShift :: Int -> Int -> LNTerm -> LNTerm
lnShift d cutoff (LNBVar k)
    | k < cutoff = LNBVar k
    | otherwise  = LNBVar (k + d)

lnShift _ _ (LNFVar x) = LNFVar x

lnShift d cutoff (LNAbs body) =
    LNAbs (lnShift d (cutoff + 1) body)

lnShift d cutoff (LNApp t1 t2) =
    LNApp (lnShift d cutoff t1) (lnShift d cutoff t2)

------------------------------------------------------------
-- Substitution for BOUND variables (used only by β-reduction)
------------------------------------------------------------

lnSubstBound :: Int -> LNTerm -> LNTerm -> LNTerm
lnSubstBound j s (LNBVar k)
    | k == j    = s
    | otherwise = LNBVar k

lnSubstBound _ _ (LNFVar x) = LNFVar x

lnSubstBound j s (LNAbs body) =
    LNAbs (lnSubstBound (j + 1) (lnShift 1 0 s) body)

lnSubstBound j s (LNApp t1 t2) =
    LNApp (lnSubstBound j s t1) (lnSubstBound j s t2)

------------------------------------------------------------
-- Substitution for FREE variables (required for TermRep)
------------------------------------------------------------

lnSubstFVar :: String -> LNTerm -> LNTerm -> LNTerm
lnSubstFVar _ _ (LNBVar k) = LNBVar k

lnSubstFVar x s (LNFVar y)
    | x == y    = s
    | otherwise = LNFVar y

lnSubstFVar x s (LNAbs body) =
    LNAbs (lnSubstFVar x s body)

lnSubstFVar x s (LNApp t1 t2) =
    LNApp (lnSubstFVar x s t1) (lnSubstFVar x s t2)

------------------------------------------------------------
-- β-reduction (TAPL-style)
------------------------------------------------------------

lnBetaReduce :: LNTerm -> Maybe LNTerm
lnBetaReduce (LNApp (LNAbs body) arg) =
    let arg'  = lnShift 1 0 arg
        body' = lnSubstBound 0 arg' body
    in Just (lnShift (-1) 0 body')

lnBetaReduce (LNApp t1 t2) =
    case lnBetaReduce t1 of
        Just t1' -> Just (LNApp t1' t2)
        Nothing  -> LNApp t1 <$> lnBetaReduce t2

lnBetaReduce (LNAbs body) =
    LNAbs <$> lnBetaReduce body

lnBetaReduce _ = Nothing

------------------------------------------------------------
-- α-equivalence
------------------------------------------------------------

lnAlphaEquiv :: LNTerm -> LNTerm -> Bool
lnAlphaEquiv t1 t2 = go 0 t1 t2
  where
    go _     (LNFVar x) (LNFVar y) = x == y
    go depth (LNAbs b1) (LNAbs b2) = go (depth + 1) b1 b2
    go depth (LNApp f1 a1) (LNApp f2 a2) =
        go depth f1 f2 && go depth a1 a2
    go _ _ _ = False

------------------------------------------------------------
-- Free variables
------------------------------------------------------------

lnFreeVars :: LNTerm -> Set.Set String
lnFreeVars (LNBVar _) = Set.empty
lnFreeVars (LNFVar x) = Set.singleton x
lnFreeVars (LNAbs body) = lnFreeVars body
lnFreeVars (LNApp t1 t2) = lnFreeVars t1 `Set.union` lnFreeVars t2

------------------------------------------------------------
-- Term size
------------------------------------------------------------

lnTermSize :: LNTerm -> Int
lnTermSize (LNBVar _)   = 1
lnTermSize (LNFVar _)   = 1
lnTermSize (LNAbs b)    = 1 + lnTermSize b
lnTermSize (LNApp t u)  = 1 + lnTermSize t + lnTermSize u
