module Web.Query.Derive

import public Responsible.API.Input
import public Language.Reflection.Record
import Data.List

%language ElabReflection

||| Derive query parameters with typed defaults for named fields.
export
deriveQueryWith : List (String, TTImp) -> Name -> Elab ()
deriveQueryWith defaults source = do
    (name, ctor, fields) <- inspectRecord source (map fst defaults)
    (first :: rest) <- traverse fieldInput fields | [] => fail "Expected at least one query field"
    let inputs = foldl (\l, r => app `(pair) [l, r]) first rest
    let vars = map (\(key, _) => var ("value_" ++ key)) fields
    let values = foldr (\x, xs => `(~(x) :: ~(xs))) `([]) vars
    let item = `([~(app (IVar EmptyFC ctor) vars)])
    let input = app `(imap) [convert values item, convert item values, inputs]
    hint ("queryFor" ++ show (dropNS name)) (app `(HasQuery) [IVar EmptyFC name]) (app `(MkQuery) [input])
  where
    convert : TTImp -> TTImp -> TTImp
    convert from to = lambda1 "values" (ICase EmptyFC [] (var "values") (Implicit EmptyFC False)
                         [PatClause EmptyFC from to])

    fieldInput : (String, TTImp) -> Elab TTImp
    fieldInput (key, ty) = case (innerMaybe ty, lookup key defaults) of
        (Just _, Just _) => fail ("Optional query field cannot have a default: " ++ key)
        (Just inner, Nothing) => pure (app `(queryOpt) [inner, strLit key])
        (Nothing, Just value) => pure (app `(queryOr) [ty, strLit key, value])
        (Nothing, Nothing) => pure (app `(queryParam) [ty, strLit key])

||| Derive query parameters from record fields, treating `Maybe` as optional.
export
deriveQuery : Name -> Elab ()
deriveQuery = deriveQueryWith []
