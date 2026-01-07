module Syntax.TermRep where

import qualified Data.Set as Set
import Syntax.Core

------------------------------------------------------------
-- | Common interface for all term representations
------------------------------------------------------------

class TermRep rep where
    --------------------------------------------------------
    -- Conversion to/from core syntax
    --------------------------------------------------------
    fromTerm :: Term -> rep
    toTerm   :: rep -> Term

    --------------------------------------------------------
    -- Core operations
    --------------------------------------------------------
    substitute :: String -> rep -> rep -> rep
    betaReduce :: rep -> Maybe rep
    alphaEquiv :: rep -> rep -> Bool

    --------------------------------------------------------
    -- Utilities
    --------------------------------------------------------
    freeVars :: rep -> Set.Set String
    termSize :: rep -> Int
