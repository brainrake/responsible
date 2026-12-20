module Network.HTTP.Middleware

import public Control.App
import public Control.App.Context
import public Network.HTTP.Types

||| A handler that returns an HTTP response or throws an error in `e`.
public export
Application : (e : List Error) -> Type
Application e =
    App {l=MayThrow} e Response


||| Return a response whether the handler returns it or throws it.
export
respond : Application (Response :: e) -> Application e
respond action = Control.App.handle action pure pure


||| Wrap a handler with middleware, outermost first.
export
middlewares : List (Application e -> Application e) -> Application e -> Application e
middlewares xs api =
    foldr apply api xs


||| Set or replace one response header.
export
header : Header -> Application e -> Application e
header h api =
    api >>= \r => pure $ setResponseHeader h r


||| Set or replace several response headers.
export
headers : Headers -> Application e -> Application e
headers h api =
    api >>= \r => pure $ setResponseHeaders h r

||| Build an Access-Control-Allow-Origin response header.
public export
allowOrigin : String -> Header
allowOrigin origin =
    ( "Access-Control-Allow-Origin", origin )

||| An HTTP response raised as an application error.
public export
data HttpError =
    MkHttpError Response


throwHttpError : Exception HttpError e => Response -> App e r
throwHttpError response =
    throw (MkHttpError response)


||| Raise a 502 Bad Gateway response.
export
throwBadGateway : Exception  HttpError e => App e r
throwBadGateway =
    throw (MkHttpError badGateway)
