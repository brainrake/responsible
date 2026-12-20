module Responsible.Client

import public Responsible.API
import public Network.HTTP.Client

fillInput : (slot : Slot) -> (Value slot -> b) -> Function slot b
fillInput Skip f = f ()
fillInput (Arg _) f = f

||| The client call type determined by an endpoint.
public export
ClientFn : Endpoint -> Type
ClientFn op = Function op.slot (ClientResult op.result)

||| Send a typed request without decoding the response.
export
callRaw : Client -> (op : Endpoint) -> Value op.slot -> ClientResult Response
callRaw client op args = do
    let parts = op.input.write args
    let target = urlFrom parts
    let configured = foldr withHeader client parts.headers
    case parts.payload of
        Nothing => request configured op.verb target
        Just body => sendJSON configured op.verb target body

||| Invoke an endpoint and decode one of its declared responses.
export
call : Client -> (op : Endpoint) -> ClientFn op
call client op = fillInput op.slot $ \args => do
    Right response <- callRaw client op args | Left err => pure (Left err)
    let True = acceptsStatus op.output response.code
        | False => pure (Left (UnexpectedStatus response))
    pure $ case op.output.decode response of
        Left err => Left (InvalidJSON err)
        Right value => Right value
