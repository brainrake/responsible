module Responsible.API.Derive

import public Language.Reflection.Record
import public Responsible.Client
import public Responsible.Server
import Data.List
import Data.Maybe
import Data.String

%language ElabReflection

validName : String -> Bool
validName name = case unpack name of
    [] => False
    c :: cs => isLower c && all (\ch => isAlphaNum ch || ch == '_') cs

-- Passing whole endpoints through Elab also normalizes their codecs and schemas.
record Operation where
    constructor MkOperation
    key : String
    args : List Type
    result : Type
    auth : Maybe AuthScheme
    captures : List (Nat, Name)
    ref : TTImp

Operations : Type
Operations = List Operation

operations : Name -> Elab Operations
operations source = do
    [(qualified, _)] <- getInfo source | _ => fail "Expected one unambiguous API declaration"
    let ref = IVar EmptyFC qualified
    ops <- the (Elab API) (check ref)
    when (null ops) $ fail "Cannot derive an empty API"
    -- Evaluate each name once before inspecting its characters.
    names <- for ops (pure . operationName)
    let entries = zip names ops
    Nothing <- pure (duplicate (map routeKey ops))
        | Just key => do
            let matches = filter ((== key) . routeKey) ops
            fail ("Duplicate route: " ++ joinBy ", " (map routeLabel matches))
    Nothing <- pure (duplicate names)
        | Just key => do
            let clashes = [routeLabel op | (name, op) <- entries, name == key]
            fail ("Duplicate operation: " ++ key ++ "\n  " ++ joinBy "\n  " clashes ++
                  "\nUse {name = \"myOperation\"} after the verb to give each route a distinct name.")
    for (zip [0 .. length ops `minus` 1] entries) $ \(i, key, op) => do
        unless (validName key) $ fail ("Invalid operation name for " ++ routeLabel op ++ ": " ++ key)
        when (length (filter isBody op.input.parts) > 1) $ fail ("Multiple bodies for " ++ key)
        let codes = map status op.output.responses
        unless (nub codes == codes) $ fail ("Ambiguous response status for " ++ key)
        -- Avoid normalizing every preceding route name for each generated type.
        pos <- quote i
        let captures = [(idx, ident ("load" ++ pathName (take end op.input.parts))) | (idx, end) <- op.input.pathArgs]
        pure (MkOperation key op.args op.result op.auth captures `(Data.List.head (drop ~(pos) ~(ref)) @{IsNonEmpty}))
  where
    routeLabel : Endpoint -> String
    routeLabel op = show op.verb ++ " " ++ pathTemplate op

    isBody : Part -> Bool
    isBody (Body _) = True
    isBody _ = False

    path : Part -> Maybe (Maybe String)
    path (Literal s) = Just (Just s)
    path (PathParam _ _) = Just Nothing
    path _ = Nothing

    routeKey : Endpoint -> (String, List (Maybe String))
    routeKey op = (show op.verb, mapMaybe path op.input.parts)

    duplicate : Ord a => List a -> Maybe a
    duplicate xs = adjacent (sort xs)
      where
        adjacent : List a -> Maybe a
        adjacent (x :: y :: rest) = if x == y then Just x else adjacent (y :: rest)
        adjacent _ = Nothing

-- Emit concrete signatures so using a field never normalizes the route tree.
signature : List Type -> TTImp -> Elab TTImp
signature args result = do
    types <- for args $ \a => quote a
    pure (foldr (\a, rest => `(~(a) -> ~(rest))) result types)

-- One verifier and credential signature per generated API.
authScheme : Operations -> Elab (Maybe TTImp)
authScheme ops = case nub (mapMaybe (.auth) ops) of
    [] => pure Nothing
    [scheme] => Just <$> quote scheme
    _ => fail "Expected one authentication scheme per API"

clientDecls : String -> Operations -> Elab (List Decl)
clientDecls label ops = do
    fields <- for ops $ \spec => do
        result <- quote spec.result
        ty <- signature spec.args `(Result ~(result))
        pure (MkIField EmptyFC MW ExplicitArg (ident spec.key) ty)
    let recordName = ident (label ++ "Client")
        ctor = ident ("Mk" ++ label ++ "Client")
        fn = ident ("connect" ++ label)
        ty = `(Client -> ~(IVar EmptyFC recordName))
        client = IVar EmptyFC (ident "transportClient")
        rhs = foldl (IApp EmptyFC) (IVar EmptyFC ctor) (map (\op => `(call ~(client) ~(op.ref))) ops)
    let decls = [ IRecord EmptyFC Nothing (SpecifiedValue Public) Nothing (MkRecord EmptyFC recordName [] [] ctor fields)
                , IClaim (NoFC (MkIClaimData MW Export [] (MkTy EmptyFC (NoFC fn) ty)))
                , IDef EmptyFC fn [PatClause EmptyFC (IApp EmptyFC (IVar EmptyFC fn) client) rhs]
                ]
    Just scheme <- authScheme ops | Nothing => pure decls
    let login = ident ("connect" ++ label ++ "As")
        loginTy = `(AuthFn ~(scheme) (Client -> Maybe ~(IVar EmptyFC recordName)))
        loginBody = `(connectAs ~(scheme) ~(IVar EmptyFC fn))
    pure $ decls ++
        [ IClaim (NoFC (MkIClaimData MW Export [] (MkTy EmptyFC (NoFC login) loginTy)))
        , IDef EmptyFC login [PatClause EmptyFC (IVar EmptyFC login) loginBody]
        ]

Loaders : Type
Loaders = List (Nat, Name, TTImp)

-- Only an absent loader leaves a capture as an ordinary handler argument.
loaders : Operation -> Elab Loaders
loaders op = do
    found <- for op.captures $ \(i, name) => do
        [(qualified, ty)] <- getType name
            | [] => pure Nothing
            | _ => fail ("Ambiguous resource loader: " ++ show name)
        when (null !(getReferredFns qualified)) $ fail ("Missing definition for resource loader: " ++ show name)
        Just row <- pure (result ty) | Nothing => fail ("Expected " ++ show name ++ " : key -> App e row")
        pure (Just (i, qualified, row))
    pure (catMaybes found)
  where
    result : TTImp -> Maybe TTImp
    result (IPi _ _ ExplicitArg _ _ (IApp _ fn row)) = do
        view <- appView fn
        if snd view.head == `{Control.App.App} then Just row else Nothing
    result (IPi _ _ ExplicitArg _ _ _) = Nothing
    result (IPi _ _ _ _ _ rest) = result rest
    result _ = Nothing

wireArgs : Operation -> List (Nat, Type)
wireArgs op = zip [0 .. length op.args `minus` 1] op.args

handlerArgs : Operation -> Loaders -> List (Nat, Type)
handlerArgs op found = filter (\(i, _) => not (elem i (map fst found))) (wireArgs op)

handlerDecls : TTImp -> TTImp -> Operations -> Elab (List Decl)
handlerDecls user extra ops = for ops $ \spec => do
    let n = spec.key
    found <- loaders spec
    let rows = [row | (_, _, row) <- found]
    unless (nub (map show rows) == map show rows) $ fail ("Duplicate resource context for " ++ n)
    let contexts : List TTImp = `(Maybe ~(user)) :: (if (isJust spec.auth) then user :: rows else rows)
    let effects = foldr (\row, rest => `(Context ~(row) :: ~(rest))) extra contexts
    result <- quote spec.result
    fn <- signature (map snd (handlerArgs spec found)) `(App e ~(result))
    let ty = `({0 e : List Error} -> Has (Context Request :: Exception Response :: ~(effects)) e => ~(fn))
    pure (IClaim (NoFC (MkIClaimData MW Private [] (MkTy EmptyFC (NoFC (ident n)) ty))))

||| Generate a flat client with `connect<Name>` and, for protected APIs, `connect<Name>As`.
export
deriveClient : String -> Name -> Elab ()
deriveClient label source = operations source >>= clientDecls label >>= declare

||| Declare handlers, replacing captures with contexts where a `load<Path>By<Key>` function exists.
export
declareHandlers : Name -> Name -> Name -> Elab ()
declareHandlers source principal effects =
    declare !(handlerDecls (IVar EmptyFC principal) `([~(IVar EmptyFC effects)]) !(operations source))

publicOperations : Name -> Elab Operations
publicOperations source = do
    ops <- operations source
    for_ ops $ \spec =>
        when (isJust spec.auth) $ fail ("Protected operation in public API: " ++ spec.key)
    pure ops

||| The API and handler requirements shared by declaration and binding.
public export
data ServerSpec
    = ||| Generate a client and public handlers with request context.
      Public String Name
    | ||| Use an API, principal type and application effects, in that order.
      Server Name Name Name

||| Declare handler signatures before their definitions.
export
declareAPI : ServerSpec -> Elab ()
declareAPI (Server source principal effects) = declareHandlers source principal effects
declareAPI (Public label source) = do
    ops <- publicOperations source
    -- Keep client projections out of the handlers' namespace.
    declare [INamespace EmptyFC (MkNS ["Clients"]) !(clientDecls label ops)]
    declare !(handlerDecls `(Void) `([]) ops)

-- Keep the wire signature, resolving keys in route order inside the auth scope.
wrapHandler : Operation -> Loaders -> TTImp -> TTImp
wrapHandler spec [] handler = handler
wrapHandler spec found handler =
    let arg = \i => "wireArg" ++ show (the Nat i)
        names = map (arg . fst) (wireArgs spec)
        plain = map (var . arg . fst) (handlerArgs spec found)
        loads = [IApp EmptyFC (IVar EmptyFC loader) (var (arg i)) | (i, loader, _) <- found]
        body = foldr (\load, k => `(resolve ~(load) ~(k))) (app handler plain) loads in
    foldr lambda1 body names

bindingsFor : Operations -> Elab TTImp
bindingsFor ops = do
    bindings <- for ops $ \spec => do
        handler <- inCurrentNS (ident spec.key)
        -- A type claim without a definition still appears in getInfo.
        when (null !(getInfo handler)) $ fail ("Missing handler: " ++ spec.key)
        when (null !(getReferredFns handler)) $ fail ("Missing handler: " ++ spec.key)
        let ref = wrapHandler spec !(loaders spec) (IVar EmptyFC handler)
        let body = ILam EmptyFC MW AutoImplicit (Just (ident "principalCtx")) (Implicit EmptyFC False) ref
        pure `(Bind ~(spec.ref) ~(body))
    pure $ foldr (\x, xs => `(~(x) :: ~(xs))) `([]) bindings

||| Bind each operation to its named handler in the current namespace.
export
bindAPI : Name -> Elab (List (Binding principal e))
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
exportAPI name (Public _ source) = do
    bindings <- publicOperations source >>= bindingsFor
    let ty = `({0 e : List Error} -> Routing e => Application e)
    exportDefinition name ty `(respond (servePublic ~(bindings)))
exportAPI name (Server source principal effects) = do
    bindings <- operations source >>= bindingsFor
    let user = IVar EmptyFC principal
    let deps = IVar EmptyFC effects
    let ty = `({0 e : List Error} -> Routing e => ~(deps) (Response :: e) => Maybe ~(user) -> Application e)
    exportDefinition name ty `(\viewer => respond (serve viewer ~(bindings)))
