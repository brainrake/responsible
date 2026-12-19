module Data.Http.DeriveQuery

import public Data.Http.ContractInput
import public Data.Http.DeriveRecord
import Data.List

%language ElabReflection

-- Build the same product for the inputs and the tuple pattern. Only imap's
-- two total conversions are generated; parsing and rendering stay in Input.
||| Derive query parameters with typed defaults for named fields.
export
deriveQueryWith : List (String, TTImp) -> Name -> Elab ()
deriveQueryWith defaults source = do
    (name, ctor, fields) <- inspectRecord source (map fst defaults)
    (first :: rest) <- traverse fieldInput fields | [] => fail "Expected at least one query field"
    let (inputs, tuple) = foldl pairField first rest
    let ty = IVar EmptyFC name
    let recordPat = app (IVar EmptyFC ctor) (map (binding . fst) fields)
    let packFields = lambda1 "values" (ICase EmptyFC [] (var "values") (Implicit EmptyFC False)
                         [PatClause EmptyFC tuple recordPat])
    let unpackFields = lambda1 "item" (ICase EmptyFC [] (var "item") ty
                           [PatClause EmptyFC recordPat tuple])
    let input = app `(imap) [packFields, unpackFields, inputs]
    hint ("queryFor" ++ show (dropNS name)) (app `(HasQuery) [ty]) (app `(MkQuery) [input])
  where
    binding : String -> TTImp
    binding key = var ("value_" ++ key)

    fieldInput : (String, TTImp) -> Elab (TTImp, TTImp)
    fieldInput (key, ty) = do
        input <- case (innerMaybe ty, lookup key defaults) of
            (Just _, Just _) => fail ("Optional query field cannot have a default: " ++ key)
            (Just inner, Nothing) => pure (app `(queryOpt) [inner, strLit key])
            (Nothing, Just value) => pure (app `(queryOr) [ty, strLit key, value])
            (Nothing, Nothing) => pure (app `(queryParam) [ty, strLit key])
        pure (input, binding key)

    pairField : (TTImp, TTImp) -> (TTImp, TTImp) -> (TTImp, TTImp)
    pairField (l, x) (r, y) = (app `(pair) [l, r], app `(MkPair) [x, y])

||| Derive query parameters from record fields, treating `Maybe` as optional.
export
deriveQuery : Name -> Elab ()
deriveQuery = deriveQueryWith []
