module Control.App.Http.Client

import Control.App.Http.Wire
import Data.Http.Codec
import Data.Http.Header
import Data.Http.Method
import Data.Http.NetworkAddress
import Data.Http.Request
import Data.Http.Response
import Data.String

public export
data ClientError = InvalidRequest String | TransportError String
                 | UnexpectedStatus Response | InvalidJSON DecodeError

export
Show ClientError where
    show (InvalidRequest msg) = "Invalid request: " ++ msg
    show (TransportError msg) = "HTTP transport: " ++ msg
    show (UnexpectedStatus r) = "HTTP " ++ show r.code
    show (InvalidJSON err) = "JSON response: " ++ show err

public export
ClientResult : Type -> Type
ClientResult a = IO (Either ClientError a)

export
record Client where
    constructor MkClient
    transport : Method -> String -> Headers -> String -> IO (Either String Response)
    basePath : String
    defaults : Headers

export
httpClient : NetworkAddress -> Client
httpClient address = MkClient (exchange address) "" []

export
localClient : (Request -> IO Response) -> Client
localClient handle = MkClient dispatch "" []
  where
    dispatch : Method -> String -> Headers -> String -> IO (Either String Response)
    dispatch m path hs body = Right <$> handle (requestFromTarget m path hs body)

export
withHeader : Header -> Client -> Client
withHeader h = { defaults $= setHeader h }

export
withBasePath : String -> Client -> Client
withBasePath path = { basePath := path }

-- Encode a single path segment or query component, not the separators.
export
urlEncode : String -> String
urlEncode = pack . concatMap escape . unpack
  where
    hex : Int -> Char
    hex n = chr (if n < 10 then 48 + n else 55 + n)
    byte : Int -> List Char
    byte b = ['%', hex (b `div` 16), hex (b `mod` 16)]
    cont : Int -> List Char
    cont b = byte (128 + b `mod` 64)
    escape : Char -> List Char
    escape c =
        let n = ord c in
        if n < 128 && (isAlphaNum c || elem c ['-', '.', '_', '~']) then [c]
        else if n < 128 then byte n
        else if n < 2048 then byte (192 + n `div` 64) ++ cont n
        else if n < 65536 then byte (224 + n `div` 4096) ++ cont (n `div` 64) ++ cont n
        else byte (240 + n `div` 262144) ++ cont (n `div` 4096) ++ cont (n `div` 64) ++ cont n

export
withQuery : String -> List (String, String) -> String
withQuery path [] = path
withQuery path pairs = path ++ (if elem '?' (unpack path) then "&" else "?") ++
    joinBy "&" (map (\(k, v) => urlEncode k ++ "=" ++ urlEncode v) pairs)

export
requestBody : Client -> Method -> String -> String -> ClientResult Response
requestBody client verb path body = do
    let target = client.basePath ++ path
    let True = isPrefixOf "/" target && all (\c => c > ' ' && ord c < 127 && c /= '#') (unpack target)
        | False => pure (Left (InvalidRequest "expected an encoded path starting with /"))
    let True = validHeader (show verb, "") && all allowed client.defaults
        | False => pure (Left (InvalidRequest "invalid method or reserved/invalid header"))
    result <- client.transport verb target client.defaults body
    pure $ case result of
        Left msg => Left (TransportError msg)
        Right r => Right r
  where
    allowed : Header -> Bool
    allowed h = validHeader h && not (elem (toLower (fst h))
        ["host", "connection", "content-length", "transfer-encoding", "expect"])

export
request : Client -> Method -> String -> ClientResult Response
request client verb path = requestBody client verb path ""

export
sendJSON : ToJSON a => Client -> Method -> String -> a -> ClientResult Response
sendJSON client verb path value =
    requestBody (withHeader ("Content-Type", "application/json") client) verb path (show (toJSON value))

-- Raw requests preserve HTTP errors. Typed consumers can opt into 2xx only.
export
expectJSON : FromJSON a => Response -> Either ClientError a
expectJSON r =
    if r.code < 200 || r.code >= 300 then Left (UnexpectedStatus r)
    else case decodeJSON r.body of
        Left err => Left (InvalidJSON err)
        Right x => Right x

export
getJSON : FromJSON a => Client -> String -> ClientResult a
getJSON client path = do
    result <- request (withHeader ("Accept", "application/json") client) Get path
    pure (result >>= expectJSON)
