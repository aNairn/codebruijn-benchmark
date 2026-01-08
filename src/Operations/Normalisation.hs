{-# LANGUAGE ScopedTypeVariables #-}

module Operations.Normalisation where

import Syntax.Core
import Syntax.TermRep
import Operations.Reduction
import qualified Representations.Named            as N
import qualified Representations.DeBruijn        as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn      as CD

------------------------------------------------------------
-- | Generic normalisation class
------------------------------------------------------------

class Normalisation rep where
    -- | Compute a β-normal form (if it exists / terminates).
    normalFormRep :: rep -> rep

------------------------------------------------------------
-- Instances for existing representations
--
-- Implemented generically by repeatedly using 'betaReduceRep'.
------------------------------------------------------------

normalFormFromReduction :: Reduction rep => rep -> rep
normalFormFromReduction t =
    case betaReduceRep t of
      Nothing  -> t
      Just t'  -> normalFormFromReduction t'

instance Normalisation N.NamedTerm where
    normalFormRep = normalFormFromReduction

instance Normalisation DB.DeBruijnTerm where
    normalFormRep = normalFormFromReduction

instance Normalisation LN.LNTerm where
    normalFormRep = normalFormFromReduction

instance Normalisation CD.CoDeBruijnTerm where
    normalFormRep = normalFormFromReduction

------------------------------------------------------------
-- | Generic normalisation on 'Term' via any representation
------------------------------------------------------------

betaNormalFormVia
    :: forall rep.
       (TermRep rep, Reduction rep, Normalisation rep)
    => (Term -> rep)  -- ^ conversion into the chosen rep
    -> Term           -- ^ input term
    -> Term
betaNormalFormVia conv t =
    let rep = conv t
    in toTerm (normalFormRep rep)

------------------------------------------------------------
-- | Per-representation normalisation on 'Term'
------------------------------------------------------------

betaNormalFormNamed :: Term -> Term
betaNormalFormNamed =
    betaNormalFormVia (fromTerm :: Term -> N.NamedTerm)

betaNormalFormDeBruijn :: Term -> Term
betaNormalFormDeBruijn =
    betaNormalFormVia (fromTerm :: Term -> DB.DeBruijnTerm)

betaNormalFormLocallyNameless :: Term -> Term
betaNormalFormLocallyNameless =
    betaNormalFormVia (fromTerm :: Term -> LN.LNTerm)

betaNormalFormCoDeBruijn :: Term -> Term
betaNormalFormCoDeBruijn =
    betaNormalFormVia (fromTerm :: Term -> CD.CoDeBruijnTerm)
