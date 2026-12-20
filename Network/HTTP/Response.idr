module Network.HTTP.Response

import Data.Buffer
import Data.List
import Data.String
import Network.HTTP.Header
import Language.JSON

||| Render a response body and choose its media type.
public export
interface Encode a where
    ||| Render the response body as text.
    encode : a -> String
    ||| Return the media type, defaulting to UTF-8 plain text.
    contentType : a -> String
    contentType _ = "text/plain; charset=utf-8"


export
Encode JSON where
    encode = show
    contentType _ = "application/json"


export
Encode String where
    encode = id

||| An HTTP status code, headers and text body.
public export
record Response where
    constructor MkResponse
    code : Int
    headers : Headers
    body : String


||| HTTP version used for serialized responses.
public export
httpVersion : String
httpVersion = "HTTP/1.1"


statusLine : Int -> String
statusLine code =
    httpVersion ++ " " ++ show code ++ " " ++ reason code ++ "\r\n"
  where
    reason : Int -> String
    reason 200 = "OK"
    reason 201 = "Created"
    reason 204 = "No Content"
    reason 400 = "Bad Request"
    reason 401 = "Unauthorized"
    reason 403 = "Forbidden"
    reason 404 = "Not Found"
    reason 405 = "Method Not Allowed"
    reason 409 = "Conflict"
    reason 415 = "Unsupported Media Type"
    reason 422 = "Unprocessable Content"
    reason 500 = "Internal Server Error"
    reason 502 = "Bad Gateway"
    reason _ = ""


||| Set the UTF-8 byte length or strip the body for 1xx, 204 and 304.
export
prepareResponse : Response -> Response
prepareResponse r =
    if r.code < 200 || r.code == 204 || r.code == 304 then
        { body := ""
        , headers $= filter (\(k, _) => toLower k /= "content-length")
        } r
    else
        { headers $= setHeader ("Content-Length", show (stringByteLength r.body)) } r


||| Serialize a complete HTTP/1.1 response.
export
encodeResponse : Response -> String
encodeResponse response =
    let r = prepareResponse response in
    statusLine r.code ++ encodeHeaders r.headers ++ "\r\n" ++ r.body


encoded : Encode a => Int -> a -> Response
encoded code val = MkResponse code [("Content-Type", contentType val)] (encode val)


||| Return 200 OK with an encoded body.
export
ok : Encode a => a -> Response
ok = encoded 200


||| Return 201 Created with an encoded body.
export
created : Encode a => a -> Response
created = encoded 201


||| Return 204 No Content.
export
noContent : Response
noContent =
    MkResponse 204 [] ""


||| Return 400 Bad Request with an encoded body.
export
badRequest : Encode a => a -> Response
badRequest = encoded 400


||| Return 401 Unauthorized.
export
unauthorized : Response
unauthorized =
    MkResponse 401 [] ""


||| Return 403 Forbidden.
export
forbidden : Response
forbidden =
    MkResponse 403 [] ""


||| Return 404 Not Found.
export
notFound : Response
notFound =
    MkResponse 404 [] ""


||| Return 405 Method Not Allowed.
export
methodNotAllowed : Response
methodNotAllowed =
    MkResponse 405 [] ""


||| Return 415 Unsupported Media Type.
export
unsupportedMediaType : Response
unsupportedMediaType = MkResponse 415 [] ""

||| Return 500 Internal Server Error.
export
serverError : Response
serverError =
    MkResponse 500 [] ""


||| Return 502 Bad Gateway.
export
badGateway : Response
badGateway =
    MkResponse 502 [] ""


||| Set or replace a response header by name.
export
setResponseHeader : Header -> Response -> Response
setResponseHeader header =
    { headers $= setHeader header }


||| Apply multiple response headers, preferring earlier entries.
export
setResponseHeaders : Headers -> Response -> Response
setResponseHeaders headers =
    { headers $= \hs => foldr setHeader hs headers  }
