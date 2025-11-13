module Representations.LocallyNameless where

import Syntax.Core
import qualified Data.Map as Map

-- Locally Nameless representation
data LNTerm
    = LNBVar Int
    | LNFVar String
    | LNAbs LNTerm
    | LNApp LNTerm LNTerm
    deriving (Eq, Show)

instance TermRep LNTerm where
    fromTerm = lnFromTerm
    toTerm = lnToTerm
    substitute = undefined
    betaReduce = undefined
    alphaEquiv = undefined
    freeVars = undefined
    termSize = undefined




-- Convert from named term
lnFromTerm :: Term -> LNTerm
lnFromTerm = fromTermWith Map.empty
    where
        fromTermWith :: Map.Map String Int -> Term -> LNTerm
        fromTermWith env (Var x) =
            case Map.lookup x env of
                Just i -> LNBVar i
                Nothing -> LNFVar x 
        fromTermWith env (Lam x body) =
            LNAbs (fromTermWith (Map.insert x 0 (Map.map (+1) env)) body)
        fromTermWith env (App t1 t2) =
            LNApp (fromTermWith env t1) (fromTermWith env t2)

-- Convert to named term
lnToTerm :: LNTerm -> Term
lnToTerm = toTermWith 0 Map.empty
  where
    toTermWith :: Int -> Map.Map Int String -> LNTerm -> Term
    toTermWith _ env (LNBVar i) =
        case Map.lookup i env of
            Just x  -> Var x
            Nothing -> error $ "Unbound de Bruijn index: " ++ show i
    toTermWith _ _ (LNFVar x) = Var x
    toTermWith depth env (LNAbs body) =
        let x = "x" ++ show depth
        in Lam x (toTermWith (depth + 1) (Map.insert 0 x (Map.mapKeys (+1) env)) body)
    toTermWith depth env (LNApp t1 t2) =
        App (toTermWith depth env t1) (toTermWith depth env t2)








