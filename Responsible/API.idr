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
operation : API -> String -> Maybe Endpoint
operation [] _ = Nothing
operation (op :: rest) key = if op.name == key then Just op else operation rest key

||| Define a named operation for an HTTP method.
public export
endpoint : {slot : Slot} -> {b : Type} -> Method -> String -> Input slot -> Output b -> API
endpoint {slot} {b} verb name input output = [EndpointDef name verb slot b input output False]

||| Define a named operation from its request input and response output.
public export
GET, POST, PUT, DELETE : {slot : Slot} -> {b : Type} -> String -> Input slot -> Output b -> API
GET = endpoint Get
POST = endpoint Post
PUT = endpoint Put
DELETE = endpoint Delete

||| Prepend a shared input to every nested operation.
public export
under : {l : Slot} -> Input l -> List API -> API
under {l} part groups = map prepend (concat groups)
  where
    prepend : Endpoint -> Endpoint
    prepend (EndpointDef n m r b input output auth) =
        EndpointDef n m (combine l r) b (part </> input) output auth

||| Prefix nested operations with a literal path segment.
public export
group : String -> List API -> API
group segment = under (s segment)

||| Require a principal for every nested operation.
public export
authenticated : List API -> API
authenticated groups = map (\op => { protected := True } op) (concat groups)

||| Select an operation with a compile-time check that its name exists.
public export
named : (api : API) -> (key : String) -> {auto 0 exists : So (isJust (operation api key))} -> Endpoint
named api key {exists} with (operation api key)
    named api key {exists = Oh} | Just op = op

||| Render the path and query components of a request.
export
urlFrom : Pieces -> String
urlFrom parts = withQuery ("/" ++ joinBy "/" (map urlEncode parts.segments)) parts.params

||| Render the path and query string for an endpoint and its arguments.
export
url : (op : Endpoint) -> Value op.slot -> String
url op args = urlFrom (op.input.write args)
