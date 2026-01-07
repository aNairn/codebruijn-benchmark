{-# OPTIONS_GHC -Wno-type-defaults #-}
module Representations.Named where

import Syntax.Core
import Syntax.TermRep
import Data.List (elemIndex)
import qualified Data.Set as Set

------------------------------------------------------------
-- | Named representation of lambda terms
------------------------------------------------------------

data NamedTerm
    = NVar String
    | NAbs String NamedTerm
    | NApp NamedTerm NamedTerm
    deriving (Eq, Show)

------------------------------------------------------------
-- TermRep instance
------------------------------------------------------------

instance TermRep NamedTerm where
    fromTerm    = namedFromTerm
    toTerm      = namedToTerm
    substitute  = namedSubstitute
    betaReduce  = namedBetaReduce
    alphaEquiv  = namedAlphaEquiv
    freeVars    = namedFreeVars
    termSize    = namedTermSize

------------------------------------------------------------
-- Basic examples
------------------------------------------------------------

idFuncNamed :: NamedTerm
idFuncNamed = NAbs "a" (NVar "a")

------------------------------------------------------------
-- Conversions to/from core Term
------------------------------------------------------------

namedFromTerm :: Term -> NamedTerm
namedFromTerm (Var x)     = NVar x
namedFromTerm (Lam x b)   = NAbs x (namedFromTerm b)
namedFromTerm (App t1 t2) = NApp (namedFromTerm t1) (namedFromTerm t2)

namedToTerm :: NamedTerm -> Term
namedToTerm (NVar x)     = Var x
namedToTerm (NAbs x b)   = Lam x (namedToTerm b)
namedToTerm (NApp t1 t2) = App (namedToTerm t1) (namedToTerm t2)

------------------------------------------------------------
-- Capture-avoiding substitution
------------------------------------------------------------

-- | Capture-avoiding substitution [x := s]t for named terms.
namedSubstitute :: String -> NamedTerm -> NamedTerm -> NamedTerm
namedSubstitute x s (NVar y)
    | x == y    = s
    | otherwise = NVar y
namedSubstitute x s (NAbs y body)
    | x == y =
        -- The binder shadows x: do not substitute under it.
        NAbs y body
    | y `elem` freeVar s =
        -- Avoid capture: rename binder y to fresh y'
        let y'    = freshVar (freeVar s ++ freeVar body)
            body' = namedSubstitute y (NVar y') body
        in NAbs y' (namedSubstitute x s body')
    | otherwise =
        NAbs y (namedSubstitute x s body)
namedSubstitute x s (NApp t1 t2) =
    NApp (namedSubstitute x s t1) (namedSubstitute x s t2)

------------------------------------------------------------
-- Free variables and fresh names
------------------------------------------------------------

-- Internal free-vars with duplicates (helper for substitution/freshVar).
freeVar :: NamedTerm -> [String]
freeVar (NVar x)       = [x]
freeVar (NAbs x body)  = filter (/= x) (freeVar body)
freeVar (NApp t1 t2)   = freeVar t1 ++ freeVar t2

-- | Public free-vars function for TermRep (deduplicated).
namedFreeVars :: NamedTerm -> Set.Set String
namedFreeVars = Set.fromList . freeVar

-- | Fresh variable generation: x0, x1, x2, ...
freshVar :: [String] -> String
freshVar used =
    head [ v
         | n <- [0..]
         , let v = "x" ++ show n
         , v `notElem` used
         ]

------------------------------------------------------------
-- One-step β-reduction (named, capture-avoiding)
------------------------------------------------------------

-- | One-step β-reduction (call-by-name style: leftmost-outermost).
namedBetaReduce :: NamedTerm -> Maybe NamedTerm
namedBetaReduce (NApp (NAbs x body) arg) =
    -- β-redex: (λx. body) arg  →  body[x := arg]
    Just (namedSubstitute x arg body)

namedBetaReduce (NApp t1 t2) =
    case namedBetaReduce t1 of
        Just t1' -> Just (NApp t1' t2)
        Nothing  -> NApp t1 <$> namedBetaReduce t2

namedBetaReduce (NAbs x body) =
    NAbs x <$> namedBetaReduce body

namedBetaReduce _ = Nothing

------------------------------------------------------------
-- α-equivalence on NamedTerm (no helper data type)
------------------------------------------------------------

-- | α-equivalence for named terms, implemented directly over NamedTerm.
namedAlphaEquiv :: NamedTerm -> NamedTerm -> Bool
namedAlphaEquiv = go [] []
  where
    -- env1, env2: lists of bound variable names (head = innermost)
    go :: [String] -> [String] -> NamedTerm -> NamedTerm -> Bool
    -- Variables
    go env1 env2 (NVar x) (NVar y) =
        case (elemIndex x env1, elemIndex y env2) of
            (Just i, Just j) -> i == j       -- both bound with same index
            (Nothing, Nothing) -> x == y     -- both free with same name
            _ -> False                       -- one bound, one free (or mismatched)
    go _ _ (NVar _) _ = False
    go _ _ _ (NVar _) = False

    -- Abstractions
    go env1 env2 (NAbs x b1) (NAbs y b2) =
        -- Push both binders into their respective environments
        go (x : env1) (y : env2) b1 b2
    go _ _ (NAbs _ _) _ = False
    go _ _ _ (NAbs _ _) = False

    -- Applications
    go env1 env2 (NApp f1 a1) (NApp f2 a2) =
        go env1 env2 f1 f2 && go env1 env2 a1 a2

------------------------------------------------------------
-- Term size
------------------------------------------------------------

-- | Size of a term = number of nodes in its syntax tree.
namedTermSize :: NamedTerm -> Int
namedTermSize (NVar _)       = 1
namedTermSize (NAbs _ body)  = 1 + namedTermSize body
namedTermSize (NApp t1 t2)   = 1 + namedTermSize t1 + namedTermSize t2
