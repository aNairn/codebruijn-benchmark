module Representations.LocallyNameless where

data LocallyNamelessTerm
    = LNBVar Int
    | LNFVar String
    | LNAbs LocallyNamelessTerm
    | LNApp LocallyNamelessTerm LocallyNamelessTerm