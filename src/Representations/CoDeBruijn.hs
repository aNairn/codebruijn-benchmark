module Representations.CoDeBruijn where

data CodeBruijnTerm
    = CBVar String
    | CBAbs Usage CodeBruijnTerm  -- Usage tracks which vars are used
    | CBApp CodeBruijnTerm CodeBruijnTerm

data Usage = Used | Unused | UsagePattern [Usage]