module Network.HTTP.Middleware

import public Control.App
import public Control.App.Context
import public Network.HTTP.Types

||| A handler that returns an HTTP response or throws an error in `e`.
public export
Application : (e : List Error) -> Type
Application e = App e Response

||| Return a response whether the handler returns it or throws it.
export
respond : Application (Response :: e) -> Application e
respond action = Control.App.handle action pure pure

||| Wrap a handler with middleware, outermost first.
export
middlewares : List (a -> a) -> a -> a
middlewares xs api = foldr apply api xs

||| Set or replace one response header.
export
header : Header -> Application e -> Application e
header h = map (setResponseHeader h)

||| Set or replace several response headers.
export
headers : Headers -> Application e -> Application e
headers hs = map (setResponseHeaders hs)

||| Build an Access-Control-Allow-Origin response header.
export
allowOrigin : String -> Header
allowOrigin origin = ("Access-Control-Allow-Origin", origin)

||| An HTTP response raised as an application error.
public export
data HttpError = MkHttpError Response

||| Raise a 502 Bad Gateway response.
export
throwBadGateway : Exception HttpError e => App e r
throwBadGateway = throw (MkHttpError badGateway)
