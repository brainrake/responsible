module Data.Http.Request

import Data.List
import Data.List1
import Data.String.Parser
import Data.Http.Method
import Data.Http.Header
import Data.Http.Jwt


||| Decoded query keys with all their values in request order.
public export
Query : Type
Query =
    List (String, List String)


||| An HTTP request with an encoded path and a decoded query.
public export
record Request where
    constructor MkRequest
    method : Method
    path : String
    query : Query
    headers : Headers
    body : String


hexDigit : Char -> Maybe Int
hexDigit c =
    if c >= '0' && c <= '9' then Just (ord c - ord '0')
    else if c >= 'a' && c <= 'f' then Just (ord c - ord 'a' + 10)
    else if c >= 'A' && c <= 'F' then Just (ord c - ord 'A' + 10)
    else Nothing


escapedByte : List Char -> Maybe (Int, List Char)
escapedByte ('%' :: a :: b :: rest) = do
    hi <- hexDigit a
    lo <- hexDigit b
    pure (hi * 16 + lo, rest)
escapedByte _ = Nothing


-- Consume one escaped UTF-8 scalar, rejecting overlong forms and surrogates.
escapedChar : List Char -> Maybe (Char, List Char)
escapedChar input = do
    (b, rest) <- escapedByte input
    if b < 128 then Just (chr b, rest)
      else if b < 194 then Nothing
      else if b < 224 then finish 1 128 (b - 192) rest
      else if b < 240 then finish 2 2048 (b - 224) rest
      else if b < 245 then finish 3 65536 (b - 240) rest
      else Nothing
  where
    finish : Nat -> Int -> Int -> List Char -> Maybe (Char, List Char)
    finish Z minimum code rest =
        if code < minimum || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)
            then Nothing
            else Just (chr code, rest)
    finish (S n) minimum code rest = do
        (b, more) <- escapedByte rest
        if b >= 128 && b < 192
            then finish n minimum (code * 64 + b - 128) more
            else Nothing


decodeComponent : Bool -> List Char -> String
decodeComponent form = pack . decode
  where
    decode : List Char -> List Char
    decode [] = []
    decode ('+' :: rest) = (if form then ' ' else '+') :: decode rest
    decode ('%' :: rest) =
        case escapedChar ('%' :: rest) of
            Just (c, more) => c :: decode more
            Nothing => '%' :: decode rest
    decode (c :: rest) = c :: decode rest


||| Percent-decode one path segment without treating plus as space.
export
decodeSegment : String -> String
decodeSegment = decodeComponent False . unpack


parseQuery : List Char -> Query
parseQuery raw =
    map (\(k, vs) => (k, reverse vs)) $ foldl add [] (forget (split (== '&') raw))
  where
    insertValue : String -> String -> Query -> Query
    insertValue k v [] = [(k, [v])]
    insertValue k v ((key, vs) :: rest) =
        if k == key then (key, v :: vs) :: rest
        else (key, vs) :: insertValue k v rest

    add : Query -> List Char -> Query
    add acc [] = acc
    add acc field =
        let (key, value) = break (== '=') field in
        insertValue (decodeComponent True key) (decodeComponent True (drop 1 value)) acc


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
