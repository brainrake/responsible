module Data.Http.Response

import Data.List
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
    httpVersion ++ " " ++ show code ++ " " ++ "Unknown" ++ "\r\n"


export
encodeResponse : Response -> String
encodeResponse r =
    statusLine r.code ++ encodeHeaders r.headers ++ "\r\n" ++ r.body


export
ok : Encode a => a -> Response
ok val =
    MkResponse 200 [] (encode val)


export
created : Encode a => a -> Response
created val =
    MkResponse 201 [] (encode val)


export
noContent : Response
noContent =
    MkResponse 204 [] ""


export
badRequest : Encode a => a -> Response
badRequest val =
    MkResponse 400 [] (encode val)


export
unauthorized : Response
unauthorized =
    MkResponse 401 [] "Unauthorized"


export
forbidden : Response
forbidden =
    MkResponse 403 [] "Forbidden"


export
notFound : Response
notFound =
    MkResponse 404 [] "Not Found"


export
methodNotAllowed : Response
methodNotAllowed =
    MkResponse 405 [] "Method Not Allowed"


export
serverError : Response
serverError =
    MkResponse 500 [] "Server Error"


export
badGateway : Response
badGateway =
    MkResponse 502 [] "Bad Gateway"


export
setResponseHeader : Header -> Response -> Response
setResponseHeader header =
    { headers $= setHeader header }


export
setResponseHeaders : Headers -> Response -> Response
setResponseHeaders headers =
    { headers $= \hs => foldr setHeader hs headers  }
