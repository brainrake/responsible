module Web.URL

import Data.String

||| Percent-encode one UTF-8 path segment or query component.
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

||| Percent-decode a query field, treating plus as space.
export
decodeField : List Char -> String
decodeField = decodeComponent True
