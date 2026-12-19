module Data.Http.NetworkAddress

import Data.Maybe
import public Network.Socket


||| A socket address and port.
public export
NetworkAddress : Type
NetworkAddress = 
    (SocketAddress, Int)


||| Parse the supported development address `127.0.0.1:8000`.
public export
networkAddressFromString : String -> Maybe NetworkAddress
networkAddressFromString str =
    if str == "127.0.0.1:8000" then
        Just (IPv4Addr 127 0 0 1, 8000)
    else
        Nothing


||| Use a supported address literal with a compile-time validity check.
public export
fromString : 
    (str : String) -> 
    {auto prf : (IsJust (networkAddressFromString str))} ->  
    NetworkAddress
fromString str {prf} with (networkAddressFromString str)
    fromString str {prf = ItIsJust} | Just addr = addr
