module Examples.Conduit.CLI

import Examples.Conduit.API
import Responsible.CLI
import Data.List
import System

connect : Endpoint -> IO Client
connect op = do
    addr <- getEnv "CONDUIT_ADDR"
    let Just server = networkAddressFromString (fromMaybe "127.0.0.1:8000" addr)
        | Nothing => die "Expected CONDUIT_ADDR=IPv4:PORT"
    Just token <- getEnv "CONDUIT_TOKEN"
        | Nothing => if protected op then die "Set CONDUIT_TOKEN" else pure (http server)
    let [ApiKey key] = nub (mapMaybe auth endpoints) | _ => die "Expected a Conduit API key"
    let Just client = connectAs (ApiKey key) id ("Token " ++ token) (http server)
        | Nothing => die "Invalid CONDUIT_TOKEN"
    pure client

main : IO ()
main = runCLI endpoints connect {note = "CONDUIT_ADDR defaults to 127.0.0.1:8000. * requires CONDUIT_TOKEN."}
