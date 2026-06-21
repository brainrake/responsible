module Data.Http.Request

import Data.String.Parser
import Data.Http.Method
import Data.Http.Header
import Data.Http.Jwt


public export
record Request where
    constructor MkRequest
    method : Method
    path : String
    query : String
    headers : Headers
    body : String


export
Show Request where
    show r = "Request: " ++ show r.method ++ " " ++ r.path


parsePathQuery: Parser (String, String)
parsePathQuery =
    (,) <$> takeWhile1 (\c => c /= '?' && c /= ' ') <*> option "" (char '?' *> takeWhile (/= ' '))


parseRequestLine : Parser (Method, String, String)
parseRequestLine =
    (,) <$> parseMethod <*>parsePathQuery <* spaces1 <* string "HTTP/1." <* (char '0' <|> char '1') <* string "\r\n"


public export
parseRequest : Parser Request
parseRequest =
    (\(m, p, q) => \h => \b => MkRequest m p q h b)
        <$> parseRequestLine <*> parseHeaders <* string "\r\n" <*> takeWhile (\_ => True) <* eos


public export
decodeRequest : String -> Either String Request
decodeRequest str =
    fst <$> parse parseRequest str
