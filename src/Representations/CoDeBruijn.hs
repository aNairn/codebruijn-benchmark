{-# OPTIONS_GHC -Wno-type-defaults #-}
module Representations.CoDeBruijn where

import Syntax.Core
import Syntax.TermRep
import qualified Data.Set as Set

------------------------------------------------------------
-- Co-de-Bruijn representation with explicit relevance
------------------------------------------------------------

-- | Thinning: order-preserving embedding
data Thinning
    = TNil              -- Empty scope
    | TDrop Thinning    -- Skip variable (o')
    | TKeep Thinning    -- Keep variable (os)
    deriving (Eq, Show)

-- | Co-de-Bruijn terms
data CoDeBruijnTerm
    = CBVar Int
    | CBAbs Usage CoDeBruijnTerm
    | CBApp CoDeBruijnTerm CoDeBruijnTerm
    deriving (Eq, Show)

-- | Usage tracking at binding sites
data Usage = Used | Unused
    deriving (Eq, Show)

-- | Term with support thinning
data ThinnedTerm = Thinned CoDeBruijnTerm Thinning
    deriving (Eq, Show)

-- | Covering: how variables distribute across subterms
data Covering
    = CLeft Covering
    | CRight Covering
    | CBoth Covering
    | CEmpty
    deriving (Eq, Show)

------------------------------------------------------------
-- TermRep instance
------------------------------------------------------------

instance TermRep CoDeBruijnTerm where
    fromTerm    = cbFromTerm
    toTerm      = cbToTerm
    substitute  = cbSubstitute
    betaReduce  = cbBetaReduce
    alphaEquiv  = cbAlphaEquiv
    freeVars    = cbFreeVars
    termSize    = cbTermSize

------------------------------------------------------------
-- Example
------------------------------------------------------------

idFuncCoDeBruijn :: CoDeBruijnTerm
idFuncCoDeBruijn = CBAbs Used (CBVar 0)

------------------------------------------------------------
-- Thinning operations
------------------------------------------------------------

tId :: Int -> Thinning
tId 0 = TNil
tId n = TKeep (tId (n - 1))

tCompose :: Thinning -> Thinning -> Thinning
tCompose _ TNil = TNil
tCompose th (TDrop ph) = TDrop (tCompose th ph)
tCompose (TDrop th) (TKeep ph) = TDrop (tCompose th ph)
tCompose (TKeep th) (TKeep ph) = TKeep (tCompose th ph)
tCompose TNil (TKeep ph) = TKeep ph

tApply :: Thinning -> Int -> Maybe Int
tApply TNil _ = Nothing
tApply (TDrop th) i = tApply th i
tApply (TKeep _) 0 = Just 0
tApply (TKeep th) i = fmap (+1) (tApply th (i-1))

tSize :: Thinning -> Int
tSize TNil = 0
tSize (TDrop th) = tSize th
tSize (TKeep th) = 1 + tSize th

------------------------------------------------------------
-- Coproduct (THE KEY OPERATION)
------------------------------------------------------------

coproduct :: Thinning -> Thinning -> (Thinning, Thinning, Thinning, Covering)
coproduct TNil TNil = (TNil, TNil, TNil, CEmpty)
coproduct TNil (TDrop ph) = (TNil, TDrop ph, TDrop ph, CRight CEmpty)
coproduct TNil (TKeep ph) = (TNil, TKeep ph, TKeep ph, CRight CEmpty)
coproduct (TDrop th) TNil = (TDrop th, TNil, TDrop th, CLeft CEmpty)
coproduct (TKeep th) TNil = (TKeep th, TNil, TKeep th, CLeft CEmpty)
coproduct (TDrop th) (TDrop ph) =
    let (th', ph', ps, c) = coproduct th ph
    in (TDrop th', TDrop ph', TDrop ps, c)
coproduct (TDrop th) (TKeep ph) =
    let (th', ph', ps, c) = coproduct th ph
    in (TDrop th', TKeep ph', TKeep ps, CRight c)
coproduct (TKeep th) (TDrop ph) =
    let (th', ph', ps, c) = coproduct th ph
    in (TKeep th', TDrop ph', TKeep ps, CLeft c)
coproduct (TKeep th) (TKeep ph) =
    let (th', ph', ps, c) = coproduct th ph
    in (TKeep th', TKeep ph', TKeep ps, CBoth c)

------------------------------------------------------------
-- Conversions
------------------------------------------------------------

cbFromTerm :: Term -> CoDeBruijnTerm
cbFromTerm t = 
    let fvs = Set.toList (collectFreeVars t)
    in fst (convert fvs t)
  where
    collectFreeVars (Var x) = Set.singleton x
    collectFreeVars (Lam x body) = Set.delete x (collectFreeVars body)
    collectFreeVars (App t1 t2) = collectFreeVars t1 `Set.union` collectFreeVars t2
    
    convert env (Var x) =
        case lookup x (zip env [0..]) of
            Just i  -> (CBVar i, mkSingleton (length env) i)
            Nothing -> error $ "Unbound variable: " ++ x
    
    convert env (App t1 t2) =
        let (cb1, th1) = convert env t1
            (cb2, th2) = convert env t2
            (_, _, thComb, _) = coproduct th1 th2
        in (CBApp cb1 cb2, thComb)
    
    convert env (Lam x body) =
        let (cbBody, thBody) = convert (x : env) body
            usage = if tApply thBody 0 == Just 0 then Used else Unused
            thResult = weakenThinning thBody
        in (CBAbs usage cbBody, thResult)
    
    mkSingleton 0 _ = TNil
    mkSingleton n i
        | i == n-1  = TKeep (mkSingleton (n-1) i)
        | otherwise = TDrop (mkSingleton (n-1) i)
    
    weakenThinning TNil = TNil
    weakenThinning (TDrop th) = th
    weakenThinning (TKeep th) = th

cbToTerm :: CoDeBruijnTerm -> Term
cbToTerm = go 0
  where
    go _ (CBVar i) = Var ("x" ++ show i)
    go depth (CBAbs _ body) =
        let x = "v" ++ show depth
        in Lam x (go (depth + 1) body)
    go depth (CBApp t1 t2) =
        App (go depth t1) (go depth t2)

------------------------------------------------------------
-- Substitution
------------------------------------------------------------

cbSubstitute :: String -> CoDeBruijnTerm -> CoDeBruijnTerm -> CoDeBruijnTerm
cbSubstitute x s t = 
    let named = cbToTerm t
        namedS = cbToTerm s
        result = substNamed x namedS named
    in cbFromTerm result
  where
    substNamed varName sub (Var y)
        | varName == y = sub
        | otherwise = Var y
    substNamed varName sub (Lam y body)
        | varName == y = Lam y body
        | otherwise = Lam y (substNamed varName sub body)
    substNamed varName sub (App t1 t2) =
        App (substNamed varName sub t1) (substNamed varName sub t2)

------------------------------------------------------------
-- β-reduction (KEY ADVANTAGE: unused vars are free!)
------------------------------------------------------------

cbBetaReduce :: CoDeBruijnTerm -> Maybe CoDeBruijnTerm
-- Unused variable: just discard argument!
cbBetaReduce (CBApp (CBAbs Unused body) _) = 
    Just body

-- Used variable: perform substitution
cbBetaReduce (CBApp (CBAbs Used body) arg) = 
    Just (openCB 0 arg body)

cbBetaReduce (CBApp t1 t2) =
    case cbBetaReduce t1 of
        Just t1' -> Just (CBApp t1' t2)
        Nothing  -> CBApp t1 <$> cbBetaReduce t2

cbBetaReduce (CBAbs usage body) =
    CBAbs usage <$> cbBetaReduce body

cbBetaReduce _ = Nothing

-- Opening: replace index with term
openCB :: Int -> CoDeBruijnTerm -> CoDeBruijnTerm -> CoDeBruijnTerm
openCB k sub (CBVar j)
    | j == k    = sub
    | j > k     = CBVar (j - 1)
    | otherwise = CBVar j
openCB k sub (CBAbs usage body) =
    CBAbs usage (openCB (k + 1) sub body)
openCB k sub (CBApp t1 t2) =
    CBApp (openCB k sub t1) (openCB k sub t2)

------------------------------------------------------------
-- α-equivalence (structural equality)
------------------------------------------------------------

cbAlphaEquiv :: CoDeBruijnTerm -> CoDeBruijnTerm -> Bool
cbAlphaEquiv = (==)

------------------------------------------------------------
-- Free variables
------------------------------------------------------------

cbFreeVars :: CoDeBruijnTerm -> Set.Set String
cbFreeVars t = collectFV (cbToTerm t)
  where
    collectFV (Var x) = Set.singleton x
    collectFV (Lam x body) = Set.delete x (collectFV body)
    collectFV (App t1 t2) = collectFV t1 `Set.union` collectFV t2

------------------------------------------------------------
-- Term size
------------------------------------------------------------

cbTermSize :: CoDeBruijnTerm -> Int
cbTermSize (CBVar _) = 1
cbTermSize (CBAbs _ body) = 1 + cbTermSize body
cbTermSize (CBApp t1 t2) = 1 + cbTermSize t1 + cbTermSize t2