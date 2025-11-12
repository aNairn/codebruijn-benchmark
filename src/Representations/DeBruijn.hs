module Representations.DeBruijn where

data DeBruijnTerm
    = DBVar Int
    | DBAbs DeBruijnTerm
    | DBApp DeBruijnTerm DeBruijnTerm