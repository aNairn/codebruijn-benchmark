module Representations.Named where

data NamedTerm
    = NVar String
    | NAbs String NamedTerm
    | NApp NamedTerm NamedTerm