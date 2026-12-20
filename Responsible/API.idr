||| Describe typed endpoints and render their URLs without a client or server.
module Responsible.API

import public Responsible.API.Input
import public Responsible.API.Output
import public Data.So
import Data.List
import Data.Maybe
import Data.String
import Language.Reflection

%language ElabReflection

||| A named operation with typed inputs, outputs and an authentication flag.
public export
record Endpoint where
    constructor EndpointDef
    alias : String
    verb : Method
    args : List Type
    result : Type
    input : Input args
    output : Output result
    protected : Bool

||| An ordered list of endpoints shared by server, client and documentation.
public export
API : Type
API = List Endpoint

||| Name a path from its last literal and trailing captures.
public export
pathName : List Part -> String
pathName = foldl step ""
  where
    camel : Bool -> List Char -> List Char
    camel _ [] = []
    camel upper (c :: cs) = if isAlphaNum c
        then (if upper then toUpper c else c) :: camel False cs
        else camel True cs

    step : String -> Part -> String
    step _ (Literal s) = pack (camel True (unpack s))
    step s (PathParam key _) = s ++ "By" ++ pack (camel True (unpack key))
    step s _ = s

||| Use the explicit name or the verb followed by the path name.
public export
operationName : Endpoint -> String
operationName op = if op.alias == "" then toLower (show op.verb) ++ pathName op.input.parts else op.alias

||| Render a route path with named captures such as `/notes/{id}`.
export
pathTemplate : Endpoint -> String
pathTemplate op = "/" ++ joinBy "/" (mapMaybe part op.input.parts)
  where
    part : Part -> Maybe String
    part (Literal s) = Just s
    part (PathParam name _) = Just ("{" ++ name ++ "}")
    part _ = Nothing

||| Look up an endpoint by its operation name at runtime.
public export
lookup : API -> String -> Maybe Endpoint
lookup [] _ = Nothing
lookup (op :: rest) key = if operationName op == key then Just op else lookup rest key

||| Use `()` for no body or a JSON type for a required body.
public export
data RequestBody : Type -> Type where
    NoBody : RequestBody ()
    AsJSON : (HasSchema a, FromJSON a, ToJSON a) => RequestBody a

||| Define an operation, optionally overriding its derived name with `{name = "..."}`.
public export
endpoint : {b : Type} -> {default "" name : String} -> Method -> (a : Type) -> RequestBody a => Output b -> API
endpoint {b} {name} verb () @{NoBody} output = [EndpointDef name verb [] b blank output False]
endpoint {b} {name} verb a @{AsJSON} output = [EndpointDef name verb [a] b (jsonBody a) output False]

||| End a bodyless route with a response, defaulting to 200.
public export
GET, DELETE : {b : Type} -> {default "" name : String} -> {default 200 status : Int} -> (Int -> Output b) -> API
GET {name} {status} out = endpoint {name} Get () (out status)
DELETE {name} {status} out = endpoint {name} Delete () (out status)

||| Default to 201 for JSON submissions and 200 for bodyless actions.
public export
postStatus : RequestBody a -> Int
postStatus NoBody = 200
postStatus AsJSON = 201

||| Submit a JSON body or `()`, overriding the default with `{status = 202}`.
public export
POST : {b : Type} -> {default "" name : String} -> (a : Type) -> {auto body : RequestBody a} ->
       {default (postStatus body) status : Int} -> (Int -> Output b) -> API
POST {name} a {body} {status} out = endpoint {name} Post a @{body} (out status)

||| Supply a JSON body or `()` and a response, defaulting to 200.
public export
PUT : {b : Type} -> {default "" name : String} -> {default 200 status : Int} ->
      (a : Type) -> RequestBody a => (Int -> Output b) -> API
PUT {name} {status} a out = endpoint {name} Put a (out status)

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
(</>) : {l : List Type} -> Routes a => Input l -> List a -> API
(</>) {l} part groups = map prepend (routes groups)
  where
    prepend : Endpoint -> Endpoint
    prepend (EndpointDef n m r b input output auth) =
        EndpointDef n m (l ++ r) b (pair part input) output auth

||| Require a principal for a single operation or a group of routes.
public export
authenticated : Routes a => List a -> API
authenticated groups = map (\op => { protected := True } op) (routes groups)

||| Resolve an operation name at compile time, leaving only an indexed lookup.
%macro
export
named : API -> String -> Elab Endpoint
named api key = do
    ref <- quote api
    pos <- position 0 api
    check `(Data.List.head (drop ~(pos) ~(ref)) @{IsNonEmpty})
  where
    position : Nat -> API -> Elab TTImp
    position i [] = fail ("Unknown operation: " ++ key)
    position i (op :: rest) = if operationName op == key then quote i else position (S i) rest

||| Render the path and query components of a request.
export
renderURL : Parts -> String
renderURL parts = withQuery ("/" ++ joinBy "/" (map urlEncode parts.segments)) parts.params

||| Render the path and query string for an endpoint and its arguments.
export
url : (op : Endpoint) -> Function op.args String
url op = curryArgs op.args (renderURL . op.input.write)
