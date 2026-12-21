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

||| Check HTTP header name and value characters.
export
validHeader : Header -> Bool
validHeader (k, v) = k /= "" && all token (unpack k) && all fieldChar (unpack v)
  where
    token : Char -> Bool
    token c = ord c < 128 && (isAlphaNum c || elem c (unpack "!#$%&'*+-.^_`|~"))

    fieldChar : Char -> Bool
    fieldChar c = c == '\t' || (c >= ' ' && ord c /= 127)

||| Serialize headers with CRLF line endings.
export
encodeHeaders : Headers -> String
encodeHeaders headers =
    case headers of
        [] => ""
        ((k, v) :: xs) => k ++ ": " ++ v ++ "\r\n" ++ encodeHeaders xs

||| Parse one header without consuming its line ending.
export
parseHeader : Parser Header
parseHeader =
    (,) <$> takeWhile1 (\c => c /= ':' && not (isSpace c)) <* char ':'
        <* takeWhile (\c => c == ' ' || c == '\t')
        <*> takeWhile (\c => c /= '\r' && c /= '\n')

||| Parse zero or more CRLF-terminated headers.
export
parseHeaders : Parser Headers
parseHeaders =
    many (parseHeader <* string "\r\n")

||| Find the first matching header, ignoring name casing.
export
lookupHeader : String -> Headers -> Maybe String
lookupHeader key headers =
    map snd (find (\(name, _) => toLower name == toLower key) headers)

||| Read a nonempty credential header, rejecting duplicate fields.
export
credentialHeader : String -> Headers -> Maybe String
credentialHeader key hs = do
    let [raw] = [v | (k, v) <- hs, toLower k == toLower key] | _ => Nothing
    let value = trim raw
    guard (value /= "")
    pure value

||| Read the credentials of a case-insensitive HTTP authorization scheme.
export
authorization : String -> Headers -> Maybe String
authorization scheme hs = do
    raw <- credentialHeader "Authorization" hs
    let (name, ' ' :: token) = break (== ' ') (unpack raw) | _ => Nothing
    guard (toLower (pack name) == toLower scheme)
    pure (pack (dropWhile (== ' ') token))

||| Replace all case-insensitive matches with one header.
export
setHeader : Header -> Headers -> Headers
setHeader (k, v) h =
    (k, v) :: filter (\(x, _) => toLower x /= toLower k) h
