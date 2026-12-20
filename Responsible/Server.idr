module Responsible.Server

import public Responsible.API
import public Network.HTTP.Server
import Data.Maybe

applyInput : (slot : Slot) -> Function slot b -> Value slot -> b
applyInput Skip f _ = f
applyInput (Arg _) f x = f x

||| The server function type, requiring a principal for protected endpoints.
public export
Handler : Type -> List Error -> Endpoint -> Type
Handler principal e op = if op.protected
    then (Context principal e => Function op.slot (App e op.result))
    else Function op.slot (App e op.result)

||| An endpoint paired with a handler of the required type.
public export
record Binding (principal : Type) (e : List Error) where
    constructor Bind
    op : Endpoint
    handler : Handler principal e op

invoke : {principal : Type} -> Maybe principal -> (op : Endpoint) ->
         Handler principal e op -> Value op.slot -> Application e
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
