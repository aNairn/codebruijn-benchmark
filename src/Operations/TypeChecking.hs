module Operations.TypeChecking
  ( Type(..)
  , TypeError(..)
  , typeOf
  ) where

import Syntax.Core
import qualified Data.Map as M

------------------------------------------------------------
-- Type errors
------------------------------------------------------------

data TypeError
    = UnboundVariable String
    | ExpectedArrow Type
    | TypeMismatch Type Type
    deriving (Eq, Show)

------------------------------------------------------------
-- Internal type environment
------------------------------------------------------------

type Env = M.Map String Type

------------------------------------------------------------
-- | Typechecking interface
------------------------------------------------------------

-- | Typecheck a term under an empty context.
typeOf :: Term -> Either TypeError Type
typeOf = typeOf' M.empty

------------------------------------------------------------
-- Core typechecking function
------------------------------------------------------------

typeOf' :: Env -> Term -> Either TypeError Type

-- Variables
typeOf' env (Var x) =
    case M.lookup x env of
      Just ty -> Right ty
      Nothing -> Left (UnboundVariable x)

-- Lambda abstraction
typeOf' env (Lam x body) =
    case M.lookup x env of
      Nothing ->
        Left (UnboundVariable ("lambda parameter " ++ x ++ " has no type annotation"))
      Just tyX -> do
        tyBody <- typeOf' env body
        return (TArr tyX tyBody)

-- Application
typeOf' env (App t1 t2) = do
    ty1 <- typeOf' env t1
    ty2 <- typeOf' env t2
    case ty1 of
      TArr argTy resTy ->
          if ty2 == argTy
             then Right resTy
             else Left (TypeMismatch argTy ty2)
      _ -> Left (ExpectedArrow ty1)
