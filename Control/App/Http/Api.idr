module Control.App.Http.Api

import Data.String
import Data.Http.Method
import Data.Http.Header
import Data.Http.Request
import Data.Http.Response
import Control.App
import Control.App.Context


||| A handler that returns an HTTP response or throws an error in `e`.
public export
Api : (e : List Error) -> Type
Api e =
    App {l=MayThrow} e Response


||| Return a response whether the handler returns it or throws it.
export
respond : Api (Response :: e) -> Api e
respond action = Control.App.handle action pure pure


||| Wrap a handler with middleware, outermost first.
export
middlewares : List (Api e -> Api e) -> Api e -> Api e
middlewares xs api =
    foldr apply api xs


||| Set or replace one response header.
export
header : Header -> Api e -> Api e
header h api =
    api >>= \r => pure $ setResponseHeader h r


||| Set or replace several response headers.
export
headers : Headers -> Api e -> Api e
headers h api =
    api >>= \r => pure $ setResponseHeaders h r
