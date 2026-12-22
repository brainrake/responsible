module Network.HTTP.BasicAuth

import Data.String
import Data.UTF8
import Network.HTTP.Middleware

base64 : List Int -> List Char
base64 [] = []
base64 (a :: rest) = digit (a `div` 4) :: case rest of
    [] => [second 0, '=', '=']
    [b] => [second b, third b 0, '=']
    b :: c :: more => second b :: third b c :: digit (c `mod` 64) :: base64 more
  where
    digit : Int -> Char
    digit 62 = '+'
    digit 63 = '/'
    digit n = if n < 26 then chr (ord 'A' + n)
              else if n < 52 then chr (ord 'a' + n - 26)
              else chr (ord '0' + n - 52)
    second : Int -> Char
    second b = digit (a `mod` 4 * 16 + b `div` 16)
    third : Int -> Int -> Char
    third b c = digit (b `mod` 16 * 4 + c `div` 64)

value : Char -> Maybe Int
value '+' = Just 62
value '/' = Just 63
value c =
    if c >= 'A' && c <= 'Z' then Just (ord c - ord 'A')
    else if c >= 'a' && c <= 'z' then Just (ord c - ord 'a' + 26)
    else if c >= '0' && c <= '9' then Just (ord c - ord '0' + 52)
    else Nothing

-- Only the last quartet can have padding, and unused bits must be zero.
decode64 : List Int -> List Char -> Maybe (List Int)
decode64 acc [] = Just (reverse acc)
decode64 acc (a :: b :: c :: d :: rest) = do
    x <- value a
    y <- value b
    let first = (x * 4 + y `div` 16) :: acc
    case (c, d, rest) of
        ('=', '=', []) => if y `mod` 16 == 0 then Just (reverse first) else Nothing
        _ => do
            z <- value c
            let second = (y `mod` 16 * 16 + z `div` 4) :: first
            case (d, rest) of
                ('=', []) => if z `mod` 4 == 0 then Just (reverse second) else Nothing
                _ => do
                    w <- value d
                    decode64 ((z `mod` 4 * 64 + w) :: second) rest
decode64 _ _ = Nothing

allowed : Char -> Bool
allowed c = c >= ' ' && ord c /= 127

||| Decode Basic credentials without verifying them.
export
basicCredentials : Headers -> Maybe (String, String)
basicCredentials hs = do
    token <- authorization "Basic" hs
    bytes <- decode64 [] (unpack token)
    chars <- decode [] bytes
    let (user, ':' :: password) = break (== ':') chars | _ => Nothing
    pure (pack user, pack password)
  where
    next : List Int -> Maybe (Int, List Int)
    next [] = Nothing
    next (b :: bs) = Just (b, bs)

    decode : List Char -> List Int -> Maybe (List Char)
    decode acc [] = Just (reverse acc)
    decode acc bytes = do
        (c, rest) <- decodeChar next bytes
        guard (allowed c)
        decode (c :: acc) rest

||| Build a UTF-8 Basic header; use only over a secure connection.
export
basicAuthorization : String -> String -> Maybe Header
basicAuthorization user password = do
    guard (not (elem ':' (unpack user)))
    let chars = unpack (user ++ ":" ++ password)
    guard (all allowed chars)
    pure ("Authorization", "Basic " ++ pack (base64 (concatMap encodeChar chars)))

||| Respond with a UTF-8 Basic challenge for the given realm.
export
basicChallenge : String -> Response
basicChallenge realm = setResponseHeader ("WWW-Authenticate", "Basic realm=\"" ++
    pack (concatMap escape (unpack realm)) ++ "\", charset=\"UTF-8\"") unauthorized
  where
    escape : Char -> List Char
    escape '"' = ['\\', '"']
    escape '\\' = ['\\', '\\']
    escape c = if c >= ' ' && c <= '~' then [c] else []

||| Challenge with 401 or supply the verified principal to the handler.
export
basicAuth : (realm : String) -> (String -> String -> App e (Maybe principal)) ->
            (Context principal e => Application e) -> (Context Request e => Application e)
basicAuth realm verify app = do
    let Just (user, password) = basicCredentials (context Request).headers | Nothing => pure (basicChallenge realm)
    Just principal <- verify user password | Nothing => pure (basicChallenge realm)
    newContext principal app
