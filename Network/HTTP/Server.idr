module Network.HTTP.Server

import public Network.HTTP.BasicAuth
import public Network.HTTP.Route
import public Network.Address
import public Control.App.Log
import Network.HTTP.Transport

||| A routed application whose only unhandled error is a route miss.
public export
0 ServerApp : Type
ServerApp = forall e. Has [Context Request, State Route String, CanIO, Log] e => Application (NoRoute :: e)

||| Pass the entry action's result to cleanup on both responses and route misses.
export
around : IO a -> (a -> IO ()) -> ServerApp -> ServerApp
around before after app = do
    resource <- primIO before
    result <- catch {err=NoRoute} (Right <$> app) (pure . Left)
    primIO (after resource)
    either throw pure result

||| Allocate once and reuse the middleware across routes that share mutable state.
export
synchronized : IO (ServerApp -> ServerApp)
synchronized = do
    Just (acquire, release) <- newLock | Nothing => pure id
    pure (around acquire (const release))

||| Run an HTTP server using the transport selected at build time.
export
listen : NetworkAddress -> ServerApp -> (CanIO es => App es ())
listen addr api = primIO $ serve addr $ \req =>
    run (withLogger putStrLn (router req api))
