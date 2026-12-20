module Language.Reflection.Record

import public Language.Reflection
import Data.List

%language ElabReflection

||| Construct an unqualified Idris name.
public export
ident : String -> Name
ident = UN . Basic

||| Build a reflected string literal.
public export
strLit : String -> TTImp
strLit = IPrimVal EmptyFC . Str

||| Refer to an unqualified name in a reflected expression.
public export
var : String -> TTImp
var = IVar EmptyFC . ident

||| Apply a reflected function to arguments in order.
public export
app : TTImp -> List TTImp -> TTImp
app = foldl (IApp EmptyFC)

||| Build a reflected lambda with one explicit argument.
public export
lambda1 : String -> TTImp -> TTImp
lambda1 n = ILam EmptyFC MW ExplicitArg (Just (ident n)) (Implicit EmptyFC False)

||| Extract the argument of a reflected `Maybe` type.
public export
innerMaybe : TTImp -> Maybe TTImp
innerMaybe (IApp _ (IVar _ n) arg) = if dropNS n == ident "Maybe" then Just arg else Nothing
innerMaybe _ = Nothing

||| Check default keys and return the record name, constructor and fields.
public export
inspectRecord : Name -> List String -> Elab (Name, Name, List (String, TTImp))
inspectRecord source defaults = do
    [(name, _)] <- getType source | _ => fail "Expected one record type"
    [ctor] <- getCons name | _ => fail "Expected a record with one constructor"
    [(_, signature)] <- getType ctor | _ => fail "Could not inspect record constructor"
    fields <- properties signature
    for_ defaults $ \k => unless (elem k (map fst fields)) $ fail ("Unknown default field: " ++ k)
    unless (nub defaults == defaults) $ fail "Duplicate default field"
    pure (name, ctor, fields)
  where
    properties : TTImp -> Elab (List (String, TTImp))
    properties (IPi _ MW ExplicitArg (Just (UN (Basic key))) ty rest) =
        ((key, ty) ::) <$> properties rest
    properties (IPi _ _ _ _ _ _) = fail "Expected named, unrestricted fields of a non-parameterized record"
    properties (IVar _ _) = pure []
    properties _ = fail "Expected a non-parameterized record"

||| Declare an exported value for implicit search.
public export
hint : String -> TTImp -> TTImp -> Elab ()
hint label ty rhs = do
    let n = ident label
    declare [IClaim (NoFC (MkIClaimData MW Public [Hint False] (MkTy EmptyFC (NoFC n) ty))),
             IDef EmptyFC n [PatClause EmptyFC (IVar EmptyFC n) rhs]]
