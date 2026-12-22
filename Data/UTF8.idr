module Data.UTF8

||| Encode one Unicode scalar as UTF-8 bytes.
export
encodeChar : Char -> List Int
encodeChar c =
    let n = ord c in
    if n < 128 then [n]
    else if n < 2048 then [192 + n `div` 64, cont n]
    else if n < 65536 then [224 + n `div` 4096, cont (n `div` 64), cont n]
    else [240 + n `div` 262144, cont (n `div` 4096), cont (n `div` 64), cont n]
  where
    cont : Int -> Int
    cont b = 128 + b `mod` 64

||| Read one UTF-8 scalar, rejecting overlong forms and surrogates.
export
decodeChar : (s -> Maybe (Int, s)) -> s -> Maybe (Char, s)
decodeChar next input = do
    (b, rest) <- next input
    if b < 0 then Nothing
      else if b < 128 then Just (chr b, rest)
      else if b < 194 then Nothing
      else if b < 224 then finish 1 128 (b - 192) rest
      else if b < 240 then finish 2 2048 (b - 224) rest
      else if b < 245 then finish 3 65536 (b - 240) rest
      else Nothing
  where
    finish : Nat -> Int -> Int -> s -> Maybe (Char, s)
    finish Z minimum code rest =
        if code < minimum || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)
            then Nothing
            else Just (chr code, rest)
    finish (S n) minimum code rest = do
        (b, more) <- next rest
        if b >= 128 && b < 192
            then finish n minimum (code * 64 + b - 128) more
            else Nothing
