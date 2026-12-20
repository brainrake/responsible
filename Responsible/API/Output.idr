module Responsible.API.Output

import public Network.HTTP.Types
import public Data.JSON.Schema

||| A response status and optional media type and schema.
public export
record ReplyInfo where
    constructor Reply
    status : Int
    media : Maybe (String, JSON)

||| Declared responses with server encoding and client decoding.
public export
record Output (a : Type) where
    constructor MkOutput
    responses : List ReplyInfo
    ||| Build a response from the handler result.
    encode : a -> Response
    ||| Decode a response into the client result type.
    decode : Response -> Either DecodeError a

||| Describe a JSON response with an explicit status and schema.
public export
jsonAt : (a : Type) -> (FromJSON a, ToJSON a) => Int -> JSON -> Output a
jsonAt a code schema = MkOutput [Reply code (Just ("application/json", schema))]
    (\x => { code := code } (ok (toJSON x))) (\r => decodeJSON r.body)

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
