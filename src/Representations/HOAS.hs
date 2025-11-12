module Representations.HOAS where

data HOASTerm
    = HOASVar String
    | HOASAbs (HOASTerm -> HOASTerm)
    | HOASApp HOASTerm HOASTerm