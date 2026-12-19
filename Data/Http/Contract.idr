module Data.Http.Contract

import Data.Http.Method
import Data.Http.Header
import Data.Http.Request
import Data.Http.Response
import Data.Http.Codec
import Data.List
import Data.String

||| Whether an input contributes an argument to the handler and client.
public export
data Slot = Skip | Arg Type

||| The input argument type, or unit for a structural input.
public export
Value : Slot -> Type
Value Skip = ()
Value (Arg a) = a

||| Pair two argument slots, dropping structural inputs.
public export
combine : Slot -> Slot -> Slot
combine Skip r = r
combine l Skip = l
combine (Arg a) (Arg b) = Arg (a, b)

||| A literal, parameter, header or body in a request description.
public export
data Part = Literal String | PathParam String JSON | QueryParam String Bool JSON
          | HeaderParam String JSON | Body JSON

||| Request components before URL and body encoding.
public export
record Pieces where
    constructor Parts
    segments : List String
    params : List (String, String)
    headers : Headers
    payload : Maybe JSON

||| A request description with matching server and client conversions.
public export
record Input (slot : Slot) where
    constructor MkInput
    parts : List Part
    ||| Decode captures and request data, returning any unused captures.
    read : List String -> Request -> Either String (Value slot, List String)
    ||| Split a typed argument into request components.
    write : Value slot -> Pieces

||| A response status and optional media type and schema.
public export
record ReplyInfo where
    constructor Reply
    status : Int
    media : Maybe (String, JSON)

||| Declared responses with server encoding and client decoding.
public export
record Output (a : Type) where
    constructor MkOutput
    responses : List ReplyInfo
    ||| Build a response from the handler result.
    encode : a -> Response
    ||| Decode a response into the client result type.
    decode : Response -> Either DecodeError a

||| A named operation with typed inputs, outputs and an authentication flag.
public export
record Endpoint where
    constructor EndpointDef
    name : String
    verb : Method
    slot : Slot
    result : Type
    input : Input slot
    output : Output result
    protected : Bool

||| An ordered list of endpoints shared by server, client and documentation.
public export
API : Type
API = List Endpoint

||| Look up an endpoint by its operation name at runtime.
public export
operation : API -> String -> Maybe Endpoint
operation [] _ = Nothing
operation (op :: rest) key = if op.name == key then Just op else operation rest key
