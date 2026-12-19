module Data.Http.Contract

import Data.Http.Method
import Data.Http.Header
import Data.Http.Request
import Data.Http.Response
import Data.Http.Codec
import Data.List
import Data.String

-- Only structural fragments (literals and groups) disappear from products.
public export
data Slot = Skip | Arg Type

public export
Value : Slot -> Type
Value Skip = ()
Value (Arg a) = a

public export
combine : Slot -> Slot -> Slot
combine Skip r = r
combine l Skip = l
combine (Arg a) (Arg b) = Arg (a, b)

public export
data Part = Literal String | PathParam String JSON | QueryParam String Bool JSON
          | HeaderParam String JSON | Body JSON

public export
record Pieces where
    constructor Parts
    segments : List String
    params : List (String, String)
    headers : Headers
    payload : Maybe JSON

public export
record Input (slot : Slot) where
    constructor MkInput
    parts : List Part
    read : List String -> Request -> Either String (Value slot, List String)
    write : Value slot -> Pieces

public export
record ReplyInfo where
    constructor Reply
    status : Int
    media : Maybe (String, JSON)

public export
record Output (a : Type) where
    constructor MkOutput
    responses : List ReplyInfo
    encode : a -> Response
    decode : Response -> Either DecodeError a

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

public export
API : Type
API = List Endpoint

public export
operation : API -> String -> Maybe Endpoint
operation [] _ = Nothing
operation (op :: rest) key = if op.name == key then Just op else operation rest key
