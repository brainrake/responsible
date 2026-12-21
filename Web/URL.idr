module Web.URL

import Data.String
import Data.UTF8

||| Percent-encode one UTF-8 path segment or query component.
export
urlEncode : String -> String
urlEncode = pack . concatMap escape . unpack
  where
    hex : Int -> Char
    hex n = chr (if n < 10 then 48 + n else 55 + n)
    byte : Int -> List Char
    byte b = ['%', hex (b `div` 16), hex (b `mod` 16)]
    escape : Char -> List Char
    escape c = if ord c < 128 && (isAlphaNum c || elem c ['-', '.', '_', '~'])
        then [c] else concatMap byte (encodeChar c)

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

decodeComponent : Bool -> List Char -> String
decodeComponent form = pack . decode
  where
    decode : List Char -> List Char
    decode [] = []
    decode ('+' :: rest) = (if form then ' ' else '+') :: decode rest
    decode ('%' :: rest) =
        case decodeChar escapedByte ('%' :: rest) of
            Just (c, more) => c :: decode more
            Nothing => '%' :: decode rest
    decode (c :: rest) = c :: decode rest

||| Percent-decode one path segment without treating plus as space.
export
decodeSegment : String -> String
decodeSegment = decodeComponent False . unpack

||| Percent-decode a query field, treating plus as space.
export
decodeField : List Char -> String
decodeField = decodeComponent True
