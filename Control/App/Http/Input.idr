module Control.App.Http.Input

import Control.App
import Control.App.Context
import Control.App.Http.Api
import Control.App.Http.Route
import Data.Http.Codec
import Data.Http.Encode
import Data.Http.Header
import Data.Http.Request
import Data.Http.Response
import Data.List
import Data.Maybe
import Data.String

invalid : String -> Response
invalid msg = badRequest (JObject [("error", JString msg)])

||| Recognize JSON and application subtypes ending in `+json`.
export
acceptsJSON : Headers -> Bool
acceptsJSON headers = case lookupHeader "Content-Type" headers of
    Nothing => False
    Just media => let mime = toLower (trim (fst (break (== ';') media))) in
        mime == "application/json" || (isPrefixOf "application/" mime && isSuffixOf "+json" mime)

||| Decode a JSON body or return 415 for the media type or 400 for invalid input.
export
jsonBody : Context Request e => (a : Type) -> FromJSON a => (a -> Api e) -> Api e
jsonBody a handler = do
    req <- getRequest
    let True = acceptsJSON req.headers
        | False => pure unsupportedMediaType
    let Right value = the (Either DecodeError a) (decodeJSON req.body)
        | Left err => pure (invalid (show err))
    handler value

||| Decode one path segment, trying the next route if parsing fails.
export
capture : Has [Context Request, State Route String, Exception NoRoute] e =>
          (a : Type) -> FromParam a => (a -> Api e) -> Api e
capture a handler = param $ \raw => case fromParam (decodeSegment raw) of
    Nothing => throw MkNoRoute
    Just value => handler value

||| Pass the raw request body to a handler.
export
textBody : Context Request e => (String -> Api e) -> Api e
textBody handler = do
    req <- getRequest
    handler req.body

||| Parse a required header or return 400.
export
requireHeader : (Context Request e, FromParam a) => String -> (a -> Api e) -> Api e
requireHeader name handler = do
    req <- getRequest
    case lookupHeader name req.headers >>= fromParam of
        Nothing => pure (invalid ("Missing or invalid header: " ++ name))
        Just value => handler value

||| Parse an optional query value, rejecting invalid or repeated values.
export
optionalQuery : (Context Request e, FromParam a) => String -> (Maybe a -> Api e) -> Api e
optionalQuery name handler = do
    req <- getRequest
    case lookup name req.query of
        Nothing => handler Nothing
        Just [raw] => case fromParam raw of
            Nothing => pure (invalid ("Invalid query parameter: " ++ name))
            Just value => handler (Just value)
        Just _ => pure (invalid ("Repeated query parameter: " ++ name))

||| Require exactly one valid value for a query key.
export
query : (Context Request e, FromParam a) => String -> (a -> Api e) -> Api e
query name handler = optionalQuery name $ \value => case value of
    Nothing => pure (invalid ("Missing query parameter: " ++ name))
    Just x => handler x

||| Use the fallback only when the query key is absent.
export
queryDefault : (Context Request e, FromParam a) => String -> a -> (a -> Api e) -> Api e
queryDefault name fallback handler = optionalQuery name (handler . fromMaybe fallback)
