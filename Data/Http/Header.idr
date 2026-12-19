module Data.Http.Header

import Data.List
import Data.String
import Data.String.Parser


public export
Header : Type
Header =
    (String, String)


public export
Headers : Type
Headers =
    List Header


public export
encodeHeaders : Headers -> String
encodeHeaders headers =
    case headers of
        [] => ""
        ((k, v) :: xs) => k ++ ": " ++ v ++ "\r\n" ++ encodeHeaders xs


public export
parseHeader : Parser Header
parseHeader =
    (,) <$> takeWhile1 (\c => c /= ':' && not (isSpace c)) <* char ':'
        <* takeWhile (\c => c == ' ' || c == '\t')
        <*> takeWhile (\c => c /= '\r' && c /= '\n')


public export
parseHeaders : Parser Headers
parseHeaders =
    many (parseHeader <* string "\r\n")


export
lookupHeader : String -> Headers -> Maybe String
lookupHeader key headers =
    map snd (find (\(name, _) => toLower name == toLower key) headers)


export
setHeader : Header -> Headers -> Headers
setHeader (k, v) h =
    (k, v) :: filter (\(x, _) => toLower x /= toLower k) h
