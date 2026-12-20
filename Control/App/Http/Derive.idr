module Control.App.Http.Derive

import public Language.Reflection
import public Control.App.Http.Contract
import Control.App
import Control.App.Context
import Control.App.Http.Api
import Control.App.Http.Client
import Control.App.Http.Route
import Data.Http.Method
import Data.Http.Request
import Data.Http.Response

import Data.List
import Data.String

%language ElabReflection

ident : String -> Name
ident = UN . Basic

validName : String -> Bool
validName name = case unpack name of
    [] => False
    c :: cs => isLower c && all (\ch => isAlphaNum ch || ch == '_') cs

-- Only names are generated. All field types and HTTP semantics reduce through
-- ordinary Idris definitions shared with the reflection-free API.
Operations : Type
Operations = List (String, Bool, TTImp)

operations : Name -> Elab Operations
operations source = do
    [(qualified, _)] <- getType source | _ => fail "Expected one unambiguous API declaration"
    let ref = IVar EmptyFC qualified
    ops <- the (Elab API) (check ref)
    when (null ops) $ fail "Cannot derive an empty API"
    for ops $ \op => do
        let key = op.name
        unless (validName key) $ fail ("Invalid operation name: " ++ key)
        unless (length (filter (\x => x.name == key) ops) == 1) $ fail ("Duplicate operation: " ++ key)
        unless (length (filter (sameRoute op) ops) == 1) $ fail ("Duplicate route for " ++ key)
        when (length (filter isBody op.input.parts) > 1) $ fail ("Multiple bodies for " ++ key)
        let codes = map status op.output.responses
        unless (nub codes == codes) $ fail ("Ambiguous response status for " ++ key)
        pure (key, op.protected, `(named ~(ref) ~(IPrimVal EmptyFC (Str key)) @{Oh}))
  where
    isBody : Part -> Bool
    isBody (Body _) = True
    isBody _ = False
    path : Part -> Maybe (Maybe String)
    path (Literal s) = Just (Just s)
    path (PathParam _ _) = Just Nothing
    path _ = Nothing
    sameRoute : Endpoint -> Endpoint -> Bool
    sameRoute x y = x.verb == y.verb && mapMaybe path x.input.parts == mapMaybe path y.input.parts

clientDecls : String -> Operations -> List Decl
clientDecls label ops =
    let recordName = ident (label ++ "Client")
        ctor = ident ("Mk" ++ label ++ "Client")
        fields = map (\(n, _, op) => MkIField EmptyFC MW ExplicitArg (ident n) `(ClientFn ~(op))) ops
        fn = ident ("connect" ++ label)
        ty = `(Client -> ~(IVar EmptyFC recordName))
        client = IVar EmptyFC (ident "transportClient")
        rhs = foldl (IApp EmptyFC) (IVar EmptyFC ctor) (map (\(_, _, op) => `(call ~(client) ~(op))) ops) in
    [ IRecord EmptyFC Nothing (SpecifiedValue Public) Nothing (MkRecord EmptyFC recordName [] [] ctor fields)
    , IClaim (NoFC (MkIClaimData MW Export [] (MkTy EmptyFC (NoFC fn) ty)))
    , IDef EmptyFC fn [PatClause EmptyFC (IApp EmptyFC (IVar EmptyFC fn) client) rhs]
    ]

handlerDecls : TTImp -> TTImp -> Operations -> List Decl
handlerDecls user extra = map $ \(n, _, op) =>
    let ty = `({0 e : List Error} -> Has (Context Request :: Exception Response :: ~(extra)) e =>
              Handler ~(user) e ~(op)) in
    IClaim (NoFC (MkIClaimData MW Private [] (MkTy EmptyFC (NoFC (ident n)) ty)))

||| Validate a contract and generate a flat client record and connector.
export
deriveAPI : String -> Name -> Elab ()
deriveAPI label source = declare (clientDecls label !(operations source))

||| Declare handlers with request context, response errors and application effects.
export
declareHandlers : Name -> Name -> Name -> Elab ()
declareHandlers source principal effects =
    declare (handlerDecls (IVar EmptyFC principal) `([~(IVar EmptyFC effects)]) !(operations source))

publicOperations : Name -> Elab Operations
publicOperations source = do
    ops <- operations source
    for_ ops $ \(name, secure, _) =>
        when secure $ fail ("Protected operation in public API: " ++ name)
    pure ops

||| The contract and handler requirements shared by declaration and binding.
public export
data ServerSpec
    = ||| Generate a client and public handlers with request context.
      PublicAPI String Name
    | ||| Use a contract, principal type and application effects, in that order.
      Handlers Name Name Name

||| Declare handler signatures before their definitions.
export
declareAPI : ServerSpec -> Elab ()
declareAPI (Handlers source principal effects) = declareHandlers source principal effects
declareAPI (PublicAPI label source) = do
    ops <- publicOperations source
    -- Keep client projections out of the handlers' namespace.
    declare [INamespace EmptyFC (MkNS ["Clients"]) (clientDecls label ops)]
    declare (handlerDecls `(Void) `([]) ops)

bindingsFor : Operations -> Elab TTImp
bindingsFor ops = do
    bindings <- for ops $ \(n, secure, op) => do
        handler <- inCurrentNS (ident n)
        -- A type claim without a definition still appears in getType. A defined
        -- App handler refers to at least its result type or implementation.
        when (null !(getType handler)) $ fail ("Missing handler: " ++ n)
        when (null !(getReferredFns handler)) $ fail ("Missing handler: " ++ n)
        let ref = IVar EmptyFC handler
        let body = if secure then ILam EmptyFC MW AutoImplicit (Just (ident "principalCtx")) (Implicit EmptyFC False) ref else ref
        pure `(Bind ~(op) ~(body))
    pure $ foldr (\x, xs => `(~(x) :: ~(xs))) `([]) bindings

||| Bind each operation to its named handler in the current namespace.
export
bindAPI : Name -> Elab (List (Bound principal e))
bindAPI source = operations source >>= bindingsFor >>= check

exportDefinition : String -> TTImp -> TTImp -> Elab ()
exportDefinition name ty body = do
    unless (validName name) $ fail ("Invalid API name: " ++ name)
    let fn = ident name
    declare [ IClaim (NoFC (MkIClaimData MW Export [] (MkTy EmptyFC (NoFC fn) ty)))
            , IDef EmptyFC fn [PatClause EmptyFC (IVar EmptyFC fn) body] ]

||| Bind the handlers and export a named API or a dispatcher taking a Maybe principal.
export
exportAPI : String -> ServerSpec -> Elab ()
exportAPI name (PublicAPI _ source) = do
    bindings <- publicOperations source >>= bindingsFor
    let ty = `({0 e : List Error} -> Routing e => Api e)
    exportDefinition name ty `(respond (servePublic ~(bindings)))
exportAPI name (Handlers source principal effects) = do
    bindings <- operations source >>= bindingsFor
    let user = IVar EmptyFC principal
    let deps = IVar EmptyFC effects
    let ty = `({0 e : List Error} -> Routing e => ~(deps) (Response :: e) => Maybe ~(user) -> Api e)
    exportDefinition name ty `(\viewer => respond (serve viewer ~(bindings)))
