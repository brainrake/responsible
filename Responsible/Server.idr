module Responsible.Server

import public Responsible.API
import Responsible.OpenAPI
import public Network.HTTP.Server
import Data.Maybe

applyArgs : Function xs b -> HList xs -> b
applyArgs f [] = f
applyArgs f (x :: rest) = applyArgs (f x) rest

||| Every handler sees the optional principal; protected handlers also get the principal.
public export
0 Handler : Type -> List Error -> (op : Endpoint) -> {default op.args args : List Type} -> Type
Handler principal e op {args} = if op.protected
    then (Has [Context (Maybe principal), Context principal] e => Function args (App e op.result))
    else (Context (Maybe principal) e => Function args (App e op.result))

||| Run a resource loader and supply its result to the nested handler.
export
resolve : App e a -> (Context a e => App e b) -> App e b
resolve fetch k = do
    row <- fetch
    newContext row k

||| An endpoint paired with a handler of the required type.
public export
record Binding (principal : Type) (e : List Error) where
    constructor Bind
    op : Endpoint
    handler : Handler principal e op

invoke : {principal : Type} -> Maybe principal -> (op : Endpoint) ->
         Handler principal e op -> HList op.args -> Application e
invoke user (EndpointDef n m xs b input out False) handler args = newContext user $ do
    result <- applyArgs handler args
    pure (out.encode result)
invoke Nothing (EndpointDef _ _ _ _ _ _ True) _ _ = pure unauthorized
invoke (Just user) (EndpointDef n m xs b input out True) handler args =
    newContext (Just user) $ newContext user $ do
        result <- applyArgs handler args
        pure (out.encode result)

hasBody : Part -> Bool
hasBody (Body _) = True
hasBody _ = False

||| Dispatch in order, rejecting anonymous requests to protected endpoints.
export
serve : {principal : Type} -> Routing e => Maybe principal -> List (Binding principal e) -> Application e
serve user bindings = Network.HTTP.Route.concat (map dispatch bindings)
  where
    dispatch : Binding principal e -> Application e
    dispatch (Bind op handler) = walk op.input.parts []
      where
        walk : List Part -> List String -> Application e
        walk (Literal name :: rest) captures = route (urlEncode name) (walk rest captures)
        walk (PathParam _ _ :: rest) captures = param $ \x => walk rest (decodeSegment x :: captures)
        walk (_ :: rest) captures = walk rest captures
        walk [] captures = method op.verb $ do
            req <- getRequest
            let False = op.protected && isNothing user | True => pure unauthorized
            let False = any hasBody op.input.parts && not (acceptsJSON req.headers)
                | True => pure unsupportedMediaType
            let Right (args, []) = op.input.read (reverse captures) req
                | Left msg => pure (badRequest (JObject [("error", JString msg)]))
                | Right _ => pure serverError
            invoke user op handler args

||| Serve public handlers without a principal.
export
servePublic : Routing e => List (Binding Void e) -> Application e
servePublic = serve Nothing

html : String -> Response
html = MkResponse 200 [("Content-Type", "text/html; charset=utf-8")]

welcome : Response
welcome = html """
    <!doctype html>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <meta name="color-scheme" content="light dark">
    <title>Responsible</title>
    <style>body { margin: 35vh 1rem 0; text-align: center; font: 1rem system-ui }</style>
    <h1>Welcome to Responsible</h1>
    <a href="/docs">API docs →</a>
    """

swagger : Response
swagger = html """
    <!doctype html>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <title>Swagger UI</title>
    <link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/swagger-ui-dist@5.36.0/swagger-ui.css"
          integrity="sha384-z/AtSaOHGn5MJ5auAHXUypohywlIWLBZo1jeGmhdpVIbCnFhxAH92cwdV41oyINc" crossorigin="anonymous">
    <div id="swagger-ui"><a href="/openapi.json">OpenAPI specification</a></div>
    <script src="https://cdn.jsdelivr.net/npm/swagger-ui-dist@5.36.0/swagger-ui-bundle.js"
            integrity="sha384-fUpRgC19yPykTqzdrUbdAg8NTiu16NEKf9U12J+IJWCg8/1mEI8f2+PEIz60Wyd+" crossorigin="anonymous"></script>
    <script>
      SwaggerUIBundle({url: "/openapi.json", dom_id: "#swagger-ui", deepLinking: true, validatorUrl: null})
    </script>
    """

||| Serve `/docs` and `/openapi.json`, linking to the docs if `/` is unhandled.
export
withDocs : Routing e => JSON -> Application e -> Application e
withDocs spec app = Network.HTTP.Route.concat
    [ route "docs" $ method Get $ pure swagger
    , route "openapi.json" $ method Get $ pure (ok spec)
    , catch app $ \miss => case miss of
        MkNoRoute => method Get $ pure welcome
        WrongMethod _ => throw miss
    ]

||| Run a local development server with Swagger UI and generated OpenAPI docs.
export
devServer : {default "127.0.0.1:8000" addr : NetworkAddress} -> {default "1.0" version : String} ->
            String -> API ->
            (forall e. Has [Context Request, State Route String, CanIO, Log] e => Application (NoRoute :: e)) ->
            IO ()
devServer {addr} {version} title endpoints app =
    let spec = openAPI title version endpoints in
    run $ listen addr (withDocs spec app)
