module Examples.Conduit.TestHTTP

import Examples.Conduit.Test
import Network.HTTP.Client
import Web.Param
import System

main : IO ()
main = do
    [_, port] <- getArgs | _ => die "Usage: conduit-tests PORT"
    let Just n = the (Maybe Int) (fromParam port) | Nothing => die "Invalid port"
    unless (n > 0 && n <= 65535) (die "Invalid port")
    exercise (http (IPv4Addr 127 0 0 1, n))
