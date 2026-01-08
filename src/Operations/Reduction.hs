{-# LANGUAGE ScopedTypeVariables #-}

module Operations.Reduction where

import Syntax.Core
import Syntax.TermRep
import qualified Representations.Named            as N
import qualified Representations.DeBruijn        as DB
import qualified Representations.LocallyNameless as LN
import qualified Representations.CoDeBruijn      as CD

------------------------------------------------------------
-- | Generic reduction class
------------------------------------------------------------

class Reduction rep where
    -- | One-step β-reduction (if any).
    betaReduceRep :: rep -> Maybe rep

------------------------------------------------------------
-- Instances for existing representations
------------------------------------------------------------

instance Reduction N.NamedTerm where
    betaReduceRep = betaReduce   -- from TermRep

instance Reduction DB.DeBruijnTerm where
    betaReduceRep = betaReduce

instance Reduction LN.LNTerm where
    betaReduceRep = betaReduce

instance Reduction CD.CoDeBruijnTerm where
    betaReduceRep = CD.cbBetaReduce

------------------------------------------------------------
-- | Generic β-reduction on 'Term' via any representation
------------------------------------------------------------

betaStepVia
    :: forall rep.
       (TermRep rep, Reduction rep)
    => (Term -> rep)  -- ^ conversion into the chosen rep
    -> Term           -- ^ input term
    -> Maybe Term
betaStepVia conv t =
    let rep = conv t
    in toTerm <$> betaReduceRep rep

------------------------------------------------------------
-- | Per-representation β-reduction on 'Term'
------------------------------------------------------------

betaStepNamed :: Term -> Maybe Term
betaStepNamed =
    betaStepVia (fromTerm :: Term -> N.NamedTerm)

betaStepDeBruijn :: Term -> Maybe Term
betaStepDeBruijn =
    betaStepVia (fromTerm :: Term -> DB.DeBruijnTerm)

betaStepLocallyNameless :: Term -> Maybe Term
betaStepLocallyNameless =
    betaStepVia (fromTerm :: Term -> LN.LNTerm)

betaStepCoDeBruijn :: Term -> Maybe Term
betaStepCoDeBruijn =
    betaStepVia (fromTerm :: Term -> CD.CoDeBruijnTerm)
