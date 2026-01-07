module Representations.HOAS where

-- import Syntax.Core
import Syntax.TermRep

data HOASTerm
    = HOASVar String
    | HOASAbs (HOASTerm -> HOASTerm)
    | HOASApp HOASTerm HOASTerm
    -- deriving (Eq, Show)

instance TermRep HOASTerm where
  fromTerm = undefined
  toTerm = undefined
  substitute = undefined
  betaReduce = undefined
  alphaEquiv = undefined
  freeVars = undefined
  termSize = undefined
