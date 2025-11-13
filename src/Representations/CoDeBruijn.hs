module Representations.CoDeBruijn where

import Syntax.Core

data CodeBruijnTerm
    = CBVar String
    | CBAbs Usage CodeBruijnTerm  -- Usage tracks which vars are used
    | CBApp CodeBruijnTerm CodeBruijnTerm
    -- deriving (Eq, Show)

instance TermRep CodeBruijnTerm where
  fromTerm = undefined
  toTerm = undefined
  substitute = undefined
  betaReduce = undefined
  alphaEquiv = undefined
  freeVars = undefined
  termSize = undefined

data Usage = Used | Unused | UsagePattern [Usage]
