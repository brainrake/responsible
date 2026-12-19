module Control.App.Http.Derive

import public Language.Reflection
import public Control.App.Http.Contract
import Control.App
import Control.App.Http.Client
import Data.Http.Method

import Data.List
import Data.String

%language ElabReflection

ident : String -> Name
ident = UN . Basic


-- Only names are generated. All field types and HTTP semantics reduce through
-- ordinary Idris definitions shared with the reflection-free API.
operations : Name -> Elab (List (String, Bool, TTImp))
operations source = do
    [(qualified, _)] <- getType source | _ => fail "Expected one unambiguous API declaration"
    let ref = IVar EmptyFC qualified
    ops <- the (Elab API) (check ref)
    when (null ops) $ fail "Cannot derive an empty API"
    for ops $ \op => do
        let key = op.name
        unless (valid (unpack key)) $ fail ("Invalid operation name: " ++ key)
        unless (length (filter (\x => x.name == key) ops) == 1) $ fail ("Duplicate operation: " ++ key)
        unless (length (filter (sameRoute op) ops) == 1) $ fail ("Duplicate route for " ++ key)
        when (length (filter isBody op.input.parts) > 1) $ fail ("Multiple bodies for " ++ key)
        let codes = map status op.output.responses
        unless (nub codes == codes) $ fail ("Ambiguous response status for " ++ key)
        pure (key, op.protected, `(named ~(ref) ~(IPrimVal EmptyFC (Str key)) @{Oh}))
  where
    valid : List Char -> Bool
    valid [] = False
    valid (c :: cs) = isLower c && all (\ch => isAlphaNum ch || ch == '_') cs
    isBody : Part -> Bool
    isBody (Body _) = True
    isBody _ = False
    path : Part -> Maybe (Maybe String)
    path (Literal s) = Just (Just s)
    path (PathParam _ _) = Just Nothing
    path _ = Nothing
    sameRoute : Endpoint -> Endpoint -> Bool
    sameRoute x y = x.verb == y.verb && mapMaybe path x.input.parts == mapMaybe path y.input.parts

||| Validate a contract and generate a flat client record and connector.
export
deriveAPI : String -> Name -> Elab ()
deriveAPI label source = do
    ops <- operations source
    let recordName = ident (label ++ "Client")
    let ctor = ident ("Mk" ++ label ++ "Client")
    let fields = map (\(n, _, op) => MkIField EmptyFC MW ExplicitArg (ident n) `(ClientFn ~(op))) ops
    declare [IRecord EmptyFC Nothing (SpecifiedValue Public) Nothing
                (MkRecord EmptyFC recordName [] [] ctor fields)]
    let fn = ident ("connect" ++ label)
    let ty = `(Client -> ~(IVar EmptyFC recordName))
    let client = IVar EmptyFC (ident "transportClient")
    let rhs = foldl (IApp EmptyFC) (IVar EmptyFC ctor) (map (\(_, _, op) => `(call ~(client) ~(op))) ops)
    declare [IClaim (NoFC (MkIClaimData MW Export [] (MkTy EmptyFC (NoFC fn) ty))),
             IDef EmptyFC fn [PatClause EmptyFC (IApp EmptyFC (IVar EmptyFC fn) client) rhs]]


||| Declare handler signatures using the server's principal and effect requirements.
export
declareHandlers : Name -> Name -> Name -> Elab ()
declareHandlers source principal needs = do
    ops <- operations source
    let user = IVar EmptyFC principal
    let deps = IVar EmptyFC needs
    claims <- for ops $ \(n, _, op) => do
        let ty = `({0 e : List Error} -> (~(deps) e) => Handler ~(user) e ~(op))
        pure (IClaim (NoFC (MkIClaimData MW Private [] (MkTy EmptyFC (NoFC (ident n)) ty))))
    declare claims

||| Bind each operation to its named handler in the current namespace.
export
bindAPI : Name -> Elab (List (Bound principal e))
bindAPI source = do
    ops <- operations source
    bindings <- for ops $ \(n, secure, op) => do
        handler <- inCurrentNS (ident n)
        -- A type claim without a definition still appears in getType. A defined
        -- App handler refers to at least its result type or implementation.
        when (null !(getType handler)) $ fail ("Missing handler: " ++ n)
        when (null !(getReferredFns handler)) $ fail ("Missing handler: " ++ n)
        let ref = IVar EmptyFC handler
        let body = if secure then ILam EmptyFC MW AutoImplicit (Just (ident "principalCtx")) (Implicit EmptyFC False) ref else ref
        pure `(Bind ~(op) ~(body))
    check $ foldr (\x, xs => `(~(x) :: ~(xs))) `([]) bindings
