module Data.Http.NetworkAddress

import public Data.Maybe
import public Network.Socket

||| A socket address and port.
public export
NetworkAddress : Type
NetworkAddress = (SocketAddress, Int)

||| Parse a dotted IPv4 address and a decimal port in 1–65535.
public export
networkAddressFromString : String -> Maybe NetworkAddress
networkAddressFromString str = do
    (a, '.' :: xs) <- decimal 255 (unpack str) | _ => Nothing
    (b, '.' :: ys) <- decimal 255 xs | _ => Nothing
    (c, '.' :: zs) <- decimal 255 ys | _ => Nothing
    (d, ':' :: ps) <- decimal 255 zs | _ => Nothing
    (port, []) <- decimal 65535 ps | _ => Nothing
    if port == 0 then Nothing else Just (IPv4Addr a b c d, port)
  where
    -- Keep the parser reducible during elaboration as well as at runtime.
    digits : Int -> Int -> List Char -> Maybe (Int, List Char)
    digits limit n [] = Just (n, [])
    digits limit n (c :: cs) =
        if c < '0' || c > '9' then Just (n, c :: cs) else
        let next = n * 10 + ord c - ord '0' in
        if next > limit then Nothing else digits limit next cs

    decimal : Int -> List Char -> Maybe (Int, List Char)
    decimal limit [] = Nothing
    decimal limit ('0' :: cs) = Just (0, cs)
    decimal limit (c :: cs) =
        if c >= '1' && c <= '9' then digits limit (ord c - ord '0') cs else Nothing

||| Check an IPv4 address and port literal at compile time.
public export
fromString : (str : String) -> {auto prf : IsJust (networkAddressFromString str)} -> NetworkAddress
fromString str {prf} with (networkAddressFromString str)
    fromString str {prf = ItIsJust} | Just addr = addr
