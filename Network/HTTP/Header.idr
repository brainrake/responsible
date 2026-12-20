module Network.HTTP.Header

import Data.List
import Data.String
import Data.String.Parser

||| A header name and value.
public export
Header : Type
Header =
    (String, String)


||| An ordered list of headers that can contain repeated names.
public export
Headers : Type
Headers =
    List Header


||| Serialize headers with CRLF line endings.
public export
encodeHeaders : Headers -> String
encodeHeaders headers =
    case headers of
        [] => ""
        ((k, v) :: xs) => k ++ ": " ++ v ++ "\r\n" ++ encodeHeaders xs


||| Parse one header without consuming its line ending.
public export
parseHeader : Parser Header
parseHeader =
    (,) <$> takeWhile1 (\c => c /= ':' && not (isSpace c)) <* char ':'
        <* takeWhile (\c => c == ' ' || c == '\t')
        <*> takeWhile (\c => c /= '\r' && c /= '\n')


||| Parse zero or more CRLF-terminated headers.
public export
parseHeaders : Parser Headers
parseHeaders =
    many (parseHeader <* string "\r\n")


||| Find the first matching header, ignoring name casing.
export
lookupHeader : String -> Headers -> Maybe String
lookupHeader key headers =
    map snd (find (\(name, _) => toLower name == toLower key) headers)


||| Replace all case-insensitive matches with one header.
export
setHeader : Header -> Headers -> Headers
setHeader (k, v) h =
    (k, v) :: filter (\(x, _) => toLower x /= toLower k) h
