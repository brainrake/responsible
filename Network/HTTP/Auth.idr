module Network.HTTP.Auth

import Data.Maybe
import Network.HTTP.Jwt
import Network.HTTP.Route

||| Require an Authorization header; the demo parser does not verify tokens.
export
authorized : Context Request e => (Context Token e => Application e) -> Application e
authorized api = do
    request <- getRequest
    maybe
        (pure unauthorized)
        (\token => newContext token api)
        (lookupHeader "Authorization" request.headers >>= parseJwt)


||| Read the token supplied by `authorized`.
export
getToken : Context Token e => App e Token
getToken =
    getContext Token


||| Placeholder login handler; does not issue a token.
export
loginJwt : Context Request e => Application e
loginJwt =
    pure (ok "Not Implemented")
