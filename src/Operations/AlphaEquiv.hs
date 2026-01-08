{-# LANGUAGE ScopedTypeVariables #-}

module Operations.AlphaEquiv where

import Syntax.Core
import Syntax.TermRep
import qualified Representations.Named            as N
import qualified Representations.DeBruijn        as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn      as CD

------------------------------------------------------------
-- | Generic alpha-equivalence class
------------------------------------------------------------

class AlphaEquiv rep where
    -- | α-equivalence in a given representation.
    alphaEquivRep :: rep -> rep -> Bool

------------------------------------------------------------
-- Instances for existing representations
------------------------------------------------------------

instance AlphaEquiv N.NamedTerm where
    alphaEquivRep = alphaEquiv    -- from TermRep

instance AlphaEquiv DB.DeBruijnTerm where
    alphaEquivRep = alphaEquiv

instance AlphaEquiv LN.LNTerm where
    alphaEquivRep = alphaEquiv

instance AlphaEquiv CD.CoDeBruijnTerm where
    alphaEquivRep = CD.cbAlphaEquiv

------------------------------------------------------------
-- | Generic alpha-equivalence on 'Term' via any representation
------------------------------------------------------------

alphaEquivVia
    :: forall rep.
       (TermRep rep, AlphaEquiv rep)
    => (Term -> rep)  -- ^ conversion into the chosen rep (usually 'fromTerm')
    -> Term           -- ^ left term
    -> Term           -- ^ right term
    -> Bool
alphaEquivVia conv t1 t2 =
    let rep1 = conv t1
        rep2 = conv t2
    in alphaEquivRep rep1 rep2

------------------------------------------------------------
-- | Per-representation alpha-equivalence on 'Term'
------------------------------------------------------------

alphaEquivNamed :: Term -> Term -> Bool
alphaEquivNamed =
    alphaEquivVia (fromTerm :: Term -> N.NamedTerm)

alphaEquivDeBruijn :: Term -> Term -> Bool
alphaEquivDeBruijn =
    alphaEquivVia (fromTerm :: Term -> DB.DeBruijnTerm)

alphaEquivLocallyNameless :: Term -> Term -> Bool
alphaEquivLocallyNameless =
    alphaEquivVia (fromTerm :: Term -> LN.LNTerm)

alphaEquivCoDeBruijn :: Term -> Term -> Bool
alphaEquivCoDeBruijn =
    alphaEquivVia (fromTerm :: Term -> CD.CoDeBruijnTerm)
