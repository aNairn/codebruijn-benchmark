{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Utils.NFDataInstances where

import Control.DeepSeq
import Syntax.Core
import qualified Representations.Named            as N
import qualified Representations.DeBruijn        as DB
import qualified Representations.LocallyNameless as LN

------------------------------------------------------------
-- NFData for Term
------------------------------------------------------------

instance NFData Term where
  rnf (Var x)       = rnf x
  rnf (Lam x t)     = rnf x `seq` rnf t
  rnf (App t1 t2)   = rnf t1 `seq` rnf t2

------------------------------------------------------------
-- NFData for NamedTerm
------------------------------------------------------------

instance NFData N.NamedTerm where
  rnf (N.NVar x)       = rnf x
  rnf (N.NAbs x t)     = rnf x `seq` rnf t
  rnf (N.NApp t1 t2)   = rnf t1 `seq` rnf t2

------------------------------------------------------------
-- NFData for DeBruijnTerm
------------------------------------------------------------

instance NFData DB.DeBruijnTerm where
  rnf (DB.DBVar i)      = rnf i
  rnf (DB.DBAbs t)      = rnf t
  rnf (DB.DBApp t1 t2)  = rnf t1 `seq` rnf t2
  rnf (DB.DBFree x)     = rnf x

------------------------------------------------------------
-- NFData for LocallyNameless Term
------------------------------------------------------------

instance NFData LN.LNTerm where
  rnf (LN.LNBVar i)     = rnf i
  rnf (LN.LNFVar x)     = rnf x
  rnf (LN.LNAbs t)      = rnf t
  rnf (LN.LNApp t1 t2)  = rnf t1 `seq` rnf t2
