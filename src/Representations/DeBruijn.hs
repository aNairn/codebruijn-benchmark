module Representations.DeBruijn where

import Syntax.Core
import qualified Data.Map.Strict as Map

data DeBruijnTerm
    = DBVar Int
    | DBAbs DeBruijnTerm
    | DBApp DeBruijnTerm DeBruijnTerm
    deriving (Eq, Show)

instance TermRep DeBruijnTerm where
    fromTerm = deBruijnFromTerm
    toTerm = deBruijnToTerm
    substitute = undefined
    betaReduce = undefined
    alphaEquiv = undefined
    freeVars = undefined
    termSize = undefined

deBruijnFromTerm :: Term -> DeBruijnTerm
deBruijnFromTerm = fromTermWith Map.empty
  where
    fromTermWith :: Map.Map String Int -> Term -> DeBruijnTerm
    fromTermWith env (Var x) = 
        case Map.lookup x env of
            Just i  -> DBVar i
            Nothing -> DBVar 999999
    fromTermWith env (Lam x body) = 
        DBAbs (fromTermWith (Map.insert x 0 (Map.map (+1) env)) body)
    fromTermWith env (App t1 t2) = 
        DBApp (fromTermWith env t1) (fromTermWith env t2)

deBruijnToTerm :: DeBruijnTerm -> Term
deBruijnToTerm = toTermWith 0
  where
    toTermWith :: Int -> DeBruijnTerm -> Term
    toTermWith _ (DBVar i) = Var ("x" ++ show i)
    toTermWith depth (DBAbs body) = 
        Lam ("x" ++ show depth) (toTermWith (depth + 1) body)
    toTermWith depth (DBApp t1 t2) = 
        App (toTermWith depth t1) (toTermWith depth t2)
