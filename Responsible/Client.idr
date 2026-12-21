module Responsible.Client

import public Responsible.API
import public Network.HTTP.Client

||| Configure a generated client with credentials of the declared scheme.
export
connectAs : (scheme : AuthScheme) -> (Client -> a) -> AuthFn scheme (Client -> Maybe a)
connectAs (Basic realm) connect = \user, password, client =>
    map (\h => connect (withHeader h client)) (authHeader (Basic realm) user password)
connectAs Bearer connect = \token, client =>
    map (\h => connect (withHeader h client)) (authHeader Bearer token)
connectAs (ApiKey name) connect = \key, client =>
    map (\h => connect (withHeader h client)) (authHeader (ApiKey name) key)

||| The client call type determined by an endpoint.
public export
Call : Endpoint -> Type
Call op = Function op.args (Result op.result)

||| Send an endpoint's decoded arguments without currying or decoding the response.
export
rawArgs : Client -> (op : Endpoint) -> HList op.args -> Result Response
rawArgs client op args = do
    let parts = op.input.write args
    let target = renderURL parts
    let configured = foldr withHeader client parts.headers
    case parts.payload of
        Nothing => request configured op.verb target
        Just body => sendJSON configured op.verb target body

||| Send a typed request without decoding the response.
export
raw : Client -> (op : Endpoint) -> Function op.args (Result Response)
raw client op = curryArgs op.args (rawArgs client op)

||| Invoke an endpoint and decode one of its declared responses.
export
call : Client -> (op : Endpoint) -> Call op
call client op = curryArgs {b = Result op.result} op.args $ \args => do
    Right response <- rawArgs client op args | Left err => pure (Left err)
    let True = accepts op.output response.code
        | False => pure (Left (UnexpectedStatus response))
    pure $ case op.output.decode response of
        Left err => Left (InvalidJSON err)
        Right value => Right value
