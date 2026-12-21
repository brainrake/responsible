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

||| Generate a flat client with `connect<Name>` and, for protected APIs, `connect<Name>As`.
export
deriveClient : String -> Name -> Elab ()
deriveClient label source = operations source >>= clientDecls label >>= declare

checkLoaders : Operations -> List Name -> Elab (List (Name, String))
checkLoaders ops names = do
    let captures = [key | op <- ops, (_, key) <- op.captures]
    let keys = map dropNS names
    for names $ \name => do
        let key = dropNS name
        unless (elem key captures) $ fail ("Unused resource loader: " ++ show name)
        when (length (filter (== key) keys) > 1) $ fail ("Duplicate resource loader: " ++ show key)
        [(qualified, ty)] <- getType name
            | [] => fail ("Unknown resource loader: " ++ show name)
            | _ => fail ("Ambiguous resource loader: " ++ show name)
        when (null !(getReferredFns qualified)) $ fail ("Missing definition for resource loader: " ++ show name)
        Just row <- pure (result ty) | Nothing => fail ("Expected " ++ show name ++ " : key -> App e row")
        pure (qualified, show row)
  where
    result : TTImp -> Maybe TTImp
    result (IPi _ _ ExplicitArg _ _ (IApp _ fn row)) = do
        view <- appView fn
        if snd view.head == `{Control.App.App} then Just row else Nothing
    result (IPi _ _ ExplicitArg _ _ _) = Nothing
    result (IPi _ _ _ _ _ rest) = result rest
    result _ = Nothing

-- Keep the wire signature, resolving keys in route order inside the auth scope.
wrapHandler : Operation -> List (Nat, Name) -> TTImp -> TTImp
wrapHandler spec [] handler = handler
wrapHandler spec found handler =
    let arg = \i => "wireArg" ++ show (the Nat i)
        indices = [0 .. length spec.args `minus` 1]
        names = map arg indices
        plain = [var (arg i) | i <- indices, not (elem i (map fst found))]
        loads = [IApp EmptyFC (IVar EmptyFC loader) (var (arg i)) | (i, loader) <- found]
        body = foldr (\load, k => `(resolve ~(load) ~(k))) (app handler plain) loads in
    foldr lambda1 body names

bindingsFor : Operations -> List Name -> Elab TTImp
bindingsFor ops loaders = do
    registered <- checkLoaders ops loaders
    bindings <- for ops $ \spec => do
        handler <- inCurrentNS (ident spec.key)
        -- A type claim without a definition still appears in getInfo.
        when (null !(getInfo handler)) $ fail ("Missing handler: " ++ spec.key)
        when (null !(getReferredFns handler)) $ fail ("Missing handler: " ++ spec.key)
        let matches = [((i, fn), row) | (i, key) <- spec.captures, (fn, row) <- registered, dropNS fn == key]
        let rows = map snd matches
        unless (nub rows == rows) $ fail ("Duplicate resource context for " ++ spec.key)
        let ref = wrapHandler spec (map fst matches) (IVar EmptyFC handler)
        let body = ILam EmptyFC MW AutoImplicit (Just (ident "principalCtx")) (Implicit EmptyFC False) ref
        pure `(Bind ~(spec.ref) ~(body))
    pure $ foldr (\x, xs => `(~(x) :: ~(xs))) `([]) bindings

||| Bind local handlers and loaders, requiring a verifier exactly when the API has protected routes.
export
bindAPI : Name -> {default Nothing auth : Maybe Name} -> {default [] loaders : List Name} -> Elab (Application e)
bindAPI source {auth} {loaders} = do
    ops <- operations source
    Nothing <- pure (find (\op => isJust op.auth && isNothing auth) ops)
        | Just op => fail ("Missing authentication verifier for " ++ op.key)
    bindings <- bindingsFor ops loaders
    Just name <- pure auth | Nothing => check `(respond (servePublic ~(bindings)))
    let verify = IVar EmptyFC name
    Just scheme <- authScheme ops | Nothing => fail ("Unused authentication verifier: " ++ show name)
    check `(respond (serveWith (verifyAuth ~(scheme) ~(verify) (context Request).headers) ~(bindings)))
