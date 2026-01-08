{-# LANGUAGE ScopedTypeVariables #-}
module Operations.Substitution where

import Syntax.Core
import Syntax.TermRep
import qualified Representations.Named as N
import qualified Representations.DeBruijn as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn as CD

------------------------------------------------------------
-- | Generic substitution class
------------------------------------------------------------
class Substitution rep where -- | Capture-avoiding substitution [x := s] t
    substituteRep :: String -> rep -> rep -> rep

------------------------------------------------------------
-- Instances for existing representations 
------------------------------------------------------------ 

-- Named terms 
instance Substitution N.NamedTerm where 
    substituteRep = substitute 
    
-- De Bruijn terms 
instance Substitution DB.DeBruijnTerm where 
    substituteRep = substitute 

-- Locally nameless terms 
instance Substitution LN.LNTerm where 
    substituteRep = substitute

-- Co-De Bruijn terms
instance Substitution CD.CoDeBruijnTerm where
    substituteRep = CD.cbSubstitute

------------------------------------------------------------ 
-- Generic substitution on 'Term' via any representation 
------------------------------------------------------------
substituteVia 
    :: forall rep. 
        (TermRep rep, Substitution rep) 
    => (Term -> rep) 
    -> String -> Term -> Term -> Term
substituteVia conv x s t = 
    let repT = conv t :: rep 
        repS = conv s :: rep 
        repR = substituteRep x repS repT 
    in toTerm repR

------------------------------------------------------------
-- | Per-representation substitution on 'Term'
------------------------------------------------------------

-- | Substitution using the Named representation
substituteNamed :: String -> Term -> Term -> Term
substituteNamed =
    substituteVia (fromTerm :: Term -> N.NamedTerm)

-- | Substitution using the DeBruijn representation
substituteDeBruijn :: String -> Term -> Term -> Term
substituteDeBruijn =
    substituteVia (fromTerm :: Term -> DB.DeBruijnTerm)

-- | Substitution using the LocallyNameless representation
substituteLocallyNameless :: String -> Term -> Term -> Term
substituteLocallyNameless =
    substituteVia (fromTerm :: Term -> LN.LNTerm)

-- | Substitution using the CoDeBruijn representation
substituteCoDeBruijn :: String -> Term -> Term -> Term
substituteCoDeBruijn =
    substituteVia (fromTerm :: Term -> CD.CoDeBruijnTerm)
