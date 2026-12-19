module Data.Http.Endpoints

import public Data.Http.ContractInput
import public Data.Http.Schema
import Data.Http.Method
import Data.Http.Header
import Data.Http.Response
import Data.Http.Encode
import Data.Maybe
import public Data.So

||| Describe a JSON response with an explicit status and schema.
public export
jsonAt : (a : Type) -> (FromJSON a, ToJSON a) => Int -> JSON -> Output a
jsonAt a code schema = MkOutput [Reply code (Just ("application/json", schema))]
    (\x => { code := code } (ok (toJSON x))) (\r => decodeJSON r.body)

||| Use a type's codecs and schema for a JSON request body.
public export
jsonInput : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => Input (Arg a)
jsonInput a = bodyJSON a (schemaOf a)

||| Describe a JSON response using the result type's schema.
public export
jsonOutput : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => Int -> Output a
jsonOutput a code = jsonAt a code (schemaOf a)

||| Wrap a JSON result in a named field on the wire only.
public export
wrappedOutput : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => String -> Int -> Output a
wrappedOutput a key code = MkOutput [Reply code (Just ("application/json", envelopeSchema key (schemaOf a)))]
    (\x => { code := code } (ok (JObject [(key, toJSON x)])))
    (\r => decodeJSON r.body >>= field key)

||| Describe a plain-text response with the given status.
public export
textOutput : Int -> Output String
textOutput code = MkOutput [Reply code (Just ("text/plain", schemaOf String))]
    (\body => { code := code } (ok body)) (Right . (.body))

||| Describe a response that must have an empty body.
public export
emptyAt : Int -> Output ()
emptyAt code = MkOutput [Reply code Nothing] (\_ => MkResponse code [] "")
    (\r => if r.body == "" then Right () else Left (Invalid "Expected empty response"))

||| Check whether an output declares a status code.
public export
acceptsStatus : Output a -> Int -> Bool
acceptsStatus out n = any (\r => r.status == n) out.responses

||| Select between two response types by status code.
public export
choice : Output a -> Output b -> Output (Either a b)
choice left right = MkOutput (left.responses ++ right.responses)
    (either left.encode right.encode)
    (\r => if acceptsStatus left r.code then Left <$> left.decode r else Right <$> right.decode r)

||| Convert a result type in both directions without changing the wire format.
public export
mapOutput : (a -> b) -> (b -> a) -> Output a -> Output b
mapOutput f g out = MkOutput out.responses (out.encode . g) (map f . out.decode)

||| Represent an empty 404 response as `Nothing`.
public export
optional : Output a -> Output (Maybe a)
optional out = mapOutput (either (const Nothing) Just) (maybe (Left ()) Right) (choice (emptyAt 404) out)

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
