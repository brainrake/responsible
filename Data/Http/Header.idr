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
    (,) <$> takeWhile1 (/= ':') <* string ":" <* spaces <*> takeUntil "\r\n"


public export
parseHeaders : Parser Headers
parseHeaders =
    many parseHeader


public export
getHeader : String -> Headers -> Maybe String
getHeader k h =
    map snd $ head' $ filter (\(x, _) => toLower x == toLower k) h


export
setHeader : Header -> Headers -> Headers
setHeader (k, v) h =
    (k, v) :: filter (\(x, _) => x /= k) h
