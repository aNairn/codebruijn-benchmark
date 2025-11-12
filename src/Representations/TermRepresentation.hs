-- Common interface for all representations
class TermRepresentation term where
    -- Core constructors
    var :: VarRef -> term
    abs :: term -> term
    app :: term -> term -> term

    -- Core operations
    subst :: term -> VarRef -> term -> term
    betaReduce :: term -> Maybe term
    alphaEquiv :: term -> term -> Bool
    typeCheck :: Context -> term -> Maybe Type

    -- Metrics
    termSize :: term -> Int
    scopeDepth :: term -> Int