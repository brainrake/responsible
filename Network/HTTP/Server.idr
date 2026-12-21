module Network.HTTP.Server

import public Network.HTTP.BasicAuth
import public Network.HTTP.Route
import public Network.Address
import public Control.App.Log
import Network.HTTP.Transport

||| Run an HTTP server using the transport selected at build time.
export
listen :
    NetworkAddress ->
    (forall e. Has [Context Request, State Route String, CanIO, Log] e => Application (NoRoute :: e)) ->
    (CanIO es => App {l=MayThrow} es ())
listen addr api = primIO $ serve addr $ \req =>
    run (withLogger putStrLn (router req api))
