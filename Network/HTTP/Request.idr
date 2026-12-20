module Network.HTTP.Request

import Data.List
import Data.String.Parser
import Network.HTTP.Method
import Network.HTTP.Header
import public Web.Query

||| An HTTP request with an encoded path and a decoded query.
public export
record Request where
    constructor MkRequest
    method : Method
    path : String
    query : Query
    headers : Headers
    body : String

||| Split a request target into its path and decoded query parameters.
export
requestFromTarget : Method -> String -> Headers -> String -> Request
requestFromTarget method target headers body =
    let (path, suffix) = break (== '?') (unpack target) in
    MkRequest method (pack path) (parseQuery (drop 1 suffix)) headers body


parseRequestStartLine : Parser (Method, String)
parseRequestStartLine =
    (,) <$> parseMethod <*> takeWhile (/= ' ') <* spaces1 <* string "HTTP/1." <* (char '0' <|> char '1') <* string "\r\n"


||| Parse a complete HTTP/1.x request including its body.
public export
parseRequest : Parser Request
parseRequest =
    (\(m, target) => requestFromTarget m target)
        <$> parseRequestStartLine <*> parseHeaders <* string "\r\n"
        <*> takeWhile (\_ => True) <* eos


||| Return `Nothing` if the request text cannot be parsed.
public export
decodeRequest : String -> Maybe Request
decodeRequest str =
    case parse parseRequest str of
        Right (ok, _) =>
            Just ok
        Left err =>
            Nothing


||| Set or replace a request header by name.
public export
setRequestHeader : Header -> Request -> Request
setRequestHeader header =
    { headers $= setHeader header }
