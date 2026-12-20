||| Describe typed endpoints and render their URLs without a client or server.
module Responsible.API

import public Responsible.API.Input
import public Responsible.API.Output
import public Data.So
import Data.Maybe
import Data.String

||| A named operation with typed inputs, outputs and an authentication flag.
public export
record Endpoint where
    constructor EndpointDef
    name : String
    verb : Method
    slot : Slot
    result : Type
    input : Input slot
    output : Output result
    protected : Bool

||| An ordered list of endpoints shared by server, client and documentation.
public export
API : Type
API = List Endpoint

||| Look up an endpoint by its operation name at runtime.
public export
lookup : API -> String -> Maybe Endpoint
lookup [] _ = Nothing
lookup (op :: rest) key = if op.name == key then Just op else lookup rest key

||| Use `()` for no body or a JSON type for a required body.
public export
data RequestBody : Type -> Type where
    NoBody : RequestBody ()
    AsJSON : (HasSchema a, FromJSON a, ToJSON a) => RequestBody a

||| Define an operation with a request type and response.
public export
endpoint : {b : Type} -> Method -> String -> (a : Type) -> RequestBody a => Output b -> API
endpoint {b} verb name () @{NoBody} output = [EndpointDef name verb Skip b blank output False]
endpoint {b} verb name a @{AsJSON} output = [EndpointDef name verb (Arg a) b (jsonBody a) output False]

||| End a route with its operation name and response.
public export
GET, DELETE : {b : Type} -> String -> Output b -> API
GET name = endpoint Get name ()
DELETE name = endpoint Delete name ()

||| Supply a JSON request type or `()` before the response.
public export
POST, PUT : {b : Type} -> String -> (a : Type) -> RequestBody a => Output b -> API
POST = endpoint Post
PUT = endpoint Put

||| Accept either a single API or a group of APIs after a prefix.
public export
interface Routes a where
    ||| Flatten a list of endpoints or APIs in declaration order.
    routes : List a -> API

public export
Routes Endpoint where
    routes = id

public export
Routes API where
    routes = concat

||| Prefix every operation in an API or group with an input.
public export
(</>) : {l : Slot} -> Routes a => Input l -> List a -> API
(</>) {l} part groups = map prepend (routes groups)
  where
    prepend : Endpoint -> Endpoint
    prepend (EndpointDef n m r b input output auth) =
        EndpointDef n m (combine l r) b (pair part input) output auth

||| Require a principal for every nested operation.
public export
authenticated : List API -> API
authenticated groups = map (\op => { protected := True } op) (concat groups)

||| Select an operation with a compile-time check that its name exists.
public export
named : (api : API) -> (key : String) -> {auto 0 exists : So (isJust (lookup api key))} -> Endpoint
named api key {exists} with (lookup api key)
    named api key {exists = Oh} | Just op = op

||| Render the path and query components of a request.
export
renderURL : Parts -> String
renderURL parts = withQuery ("/" ++ joinBy "/" (map urlEncode parts.segments)) parts.params

||| Render the path and query string for an endpoint and its arguments.
export
url : (op : Endpoint) -> Value op.slot -> String
url op args = renderURL (op.input.write args)
