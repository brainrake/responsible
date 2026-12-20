module Control.App.Http.Contract

import public Data.Http.Endpoints
import public Data.Http.OpenAPI
import Control.App
import Control.App.Context
import Control.App.Http.Api
import Control.App.Http.Client
import Control.App.Http.Input
import Data.Maybe
import Control.App.Http.Route
import Data.Http.Method
import Data.Http.Request
import Data.Http.Response
import Data.Http.Encode
import Data.Http.Header
import Data.List
import Data.String

||| Add an argument only when the input carries a value.
public export
Function : Slot -> Type -> Type
Function Skip result = result
Function (Arg a) result = a -> result

applyInput : (slot : Slot) -> Function slot b -> Value slot -> b
applyInput Skip f _ = f
applyInput (Arg _) f x = f x

fillInput : (slot : Slot) -> (Value slot -> b) -> Function slot b
fillInput Skip f = f ()
fillInput (Arg _) f = f

||| The client call type determined by an endpoint.
public export
ClientFn : Endpoint -> Type
ClientFn op = Function op.slot (ClientResult op.result)

urlFrom : Pieces -> String
urlFrom parts = withQuery ("/" ++ joinBy "/" (map urlEncode parts.segments)) parts.params

||| Render the path and query string for an endpoint and its arguments.
export
url : (op : Endpoint) -> Value op.slot -> String
url op args = urlFrom (op.input.write args)

||| Send a typed request without decoding the response.
export
callRaw : Client -> (op : Endpoint) -> Value op.slot -> ClientResult Response
callRaw client op args = do
    let parts = op.input.write args
    let target = urlFrom parts
    let configured = foldr withHeader client parts.headers
    case parts.payload of
        Nothing => request configured op.verb target
        Just body => sendJSON configured op.verb target body

||| Invoke an endpoint and decode one of its declared responses.
export
call : Client -> (op : Endpoint) -> ClientFn op
call client op = fillInput op.slot $ \args => do
    Right response <- callRaw client op args | Left err => pure (Left err)
    let True = acceptsStatus op.output response.code
        | False => pure (Left (UnexpectedStatus response))
    pure $ case op.output.decode response of
        Left err => Left (InvalidJSON err)
        Right value => Right value

||| The server function type, requiring a principal for protected endpoints.
public export
Handler : Type -> List Error -> Endpoint -> Type
Handler principal e op = if op.protected
    then (Context principal e => Function op.slot (App e op.result))
    else Function op.slot (App e op.result)

||| An endpoint paired with a handler of the required type.
public export
record Bound (principal : Type) (e : List Error) where
    constructor Bind
    op : Endpoint
    handler : Handler principal e op

invoke : {principal : Type} -> Maybe principal -> (op : Endpoint) ->
         Handler principal e op -> Value op.slot -> Api e
invoke user (EndpointDef n m slot b input out False) handler args = do
    result <- applyInput slot handler args
    pure (out.encode result)
invoke Nothing (EndpointDef _ _ _ _ _ _ True) _ _ = pure unauthorized
invoke (Just user) (EndpointDef n m slot b input out True) handler args = newContext user $ do
    result <- applyInput slot handler args
    pure (out.encode result)

hasBody : Part -> Bool
hasBody (Body _) = True
hasBody _ = False

||| Dispatch in order, supplying the principal only to protected handlers.
export
serve : {principal : Type} -> Routing e => Maybe principal -> List (Bound principal e) -> Api e
serve user bindings = Control.App.Http.Route.concat (map dispatch bindings)
  where
    dispatch : Bound principal e -> Api e
    dispatch (Bind op handler) = walk op.input.parts []
      where
        walk : List Part -> List String -> Api e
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
servePublic : Routing e => List (Bound Void e) -> Api e
servePublic = serve Nothing
