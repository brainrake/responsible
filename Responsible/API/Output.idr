module Responsible.API.Output

import public Network.HTTP.Types
import public Data.JSON.Schema

||| A response status and optional media type and schema.
public export
record ResponseSpec where
    constructor Reply
    status : Int
    media : Maybe (String, JSON)

||| Declared responses with server encoding and client decoding.
public export
record Output (a : Type) where
    constructor MkOutput
    responses : List ResponseSpec
    ||| Build a response from the handler result.
    encode : a -> Response
    ||| Decode a response into the client result type.
    decode : Response -> Either DecodeError a

||| Describe a JSON response with an explicit schema.
public export
jsonWith : (a : Type) -> (FromJSON a, ToJSON a) => JSON -> Int -> Output a
jsonWith a schema code = MkOutput [Reply code (Just ("application/json", schema))]
    (\x => { code := code } (ok (toJSON x))) (\r => decodeJSON r.body)

||| Describe a JSON response using the result type's schema.
public export
json : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => Int -> Output a
json a = jsonWith a (schemaOf a)

||| Wrap a JSON result in a named field on the wire only.
public export
wrapped : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => String -> Int -> Output a
wrapped a key code = MkOutput [Reply code (Just ("application/json", envelopeSchema key (schemaOf a)))]
    (\x => { code := code } (ok (JObject [(key, toJSON x)])))
    (\r => decodeJSON r.body >>= field key)

||| Describe a plain-text response with the given status.
public export
text : Int -> Output String
text code = MkOutput [Reply code (Just ("text/plain", schemaOf String))]
    (\body => { code := code } (ok body)) (Right . (.body))

||| Describe a response that must have an empty body.
public export
empty : Int -> Output ()
empty code = MkOutput [Reply code Nothing] (\_ => MkResponse code [] "")
    (\r => if r.body == "" then Right () else Left (Invalid "Expected empty response"))

||| Always return an empty 204 response.
public export
noContent : Int -> Output ()
noContent _ = empty 204

||| Check whether an output declares a status code.
public export
accepts : Output a -> Int -> Bool
accepts out n = any (\r => r.status == n) out.responses

||| Use a fixed status for `Left` and the verb's success status for `Right`.
public export
choice : Output a -> (Int -> Output b) -> Int -> Output (Either a b)
choice left success code =
    let right = success code in
    MkOutput (left.responses ++ right.responses)
        (either left.encode right.encode)
        (\r => if accepts left r.code then Left <$> left.decode r else Right <$> right.decode r)

||| Convert a result type in both directions without changing the wire format.
public export
imap : (a -> b) -> (b -> a) -> (Int -> Output a) -> Int -> Output b
imap f g output code =
    let out = output code in MkOutput out.responses (out.encode . g) (map f . out.decode)

||| Represent an empty 404 response as `Nothing`.
public export
optional : (Int -> Output a) -> Int -> Output (Maybe a)
optional out = imap (either (const Nothing) Just) (maybe (Left ()) Right) (choice (empty 404) out)
