module Data.Http.Response

import Data.Buffer
import Data.List
import Data.String
import Data.Http.Header
import Data.Http.Encode
import Language.JSON


public export
record Response where
    constructor MkResponse
    code : Int
    headers : Headers
    body : String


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


export
prepareResponse : Response -> Response
prepareResponse r =
    if r.code < 200 || r.code == 204 || r.code == 304 then
        { body := ""
        , headers $= filter (\(k, _) => toLower k /= "content-length")
        } r
    else
        { headers $= setHeader ("Content-Length", show (stringByteLength r.body)) } r


export
encodeResponse : Response -> String
encodeResponse response =
    let r = prepareResponse response in
    statusLine r.code ++ encodeHeaders r.headers ++ "\r\n" ++ r.body


encoded : Encode a => Int -> a -> Response
encoded code val = MkResponse code [("Content-Type", contentType val)] (encode val)


export
ok : Encode a => a -> Response
ok = encoded 200


export
created : Encode a => a -> Response
created = encoded 201


export
noContent : Response
noContent =
    MkResponse 204 [] ""


export
badRequest : Encode a => a -> Response
badRequest = encoded 400


export
unauthorized : Response
unauthorized =
    MkResponse 401 [] ""


export
forbidden : Response
forbidden =
    MkResponse 403 [] ""


export
notFound : Response
notFound =
    MkResponse 404 [] ""


export
methodNotAllowed : Response
methodNotAllowed =
    MkResponse 405 [] ""


export
unsupportedMediaType : Response
unsupportedMediaType = MkResponse 415 [] ""

export
serverError : Response
serverError =
    MkResponse 500 [] ""


export
badGateway : Response
badGateway =
    MkResponse 502 [] ""


export
setResponseHeader : Header -> Response -> Response
setResponseHeader header =
    { headers $= setHeader header }


export
setResponseHeaders : Headers -> Response -> Response
setResponseHeaders headers =
    { headers $= \hs => foldr setHeader hs headers  }
