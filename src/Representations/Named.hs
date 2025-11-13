module Representations.Named where

import Syntax.Core

data NamedTerm
    = NVar String
    | NAbs String NamedTerm
    | NApp NamedTerm NamedTerm
    deriving (Eq, Show)

instance TermRep NamedTerm where
    fromTerm = namedFromTerm
    toTerm = namedToTerm
    substitute = undefined
    betaReduce = undefined
    alphaEquiv = undefined
    freeVars = undefined
    termSize = undefined

namedFromTerm :: Term -> NamedTerm
namedFromTerm (Var x) = NVar x
namedFromTerm (Lam x body) = NAbs x (namedFromTerm body)
namedFromTerm (App t1 t2) = NApp (namedFromTerm t1) (namedFromTerm t2)

namedToTerm :: NamedTerm -> Term
namedToTerm (NVar x) = Var x
namedToTerm (NAbs x body) = Lam x (namedToTerm body)
namedToTerm (NApp t1 t2) = App (namedToTerm t1) (namedToTerm t2)