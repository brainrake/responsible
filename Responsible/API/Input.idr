module Responsible.API.Input

import public Network.HTTP.Types
import public Data.JSON.Schema
import public Web.Param
import Data.List
import Data.Maybe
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

||| Add an argument only when the input carries a value.
public export
Function : Slot -> Type -> Type
Function Skip result = result
Function (Arg a) result = a -> result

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

||| Match no additional input and supply no argument.
public export
blank : Input Skip
blank = MkInput [] (\captures, _ => Right ((), captures)) (\_ => Parts [] [] [] Nothing)

||| Match a literal path segment without adding an argument.
public export
s : String -> Input Skip
s literal = MkInput [Literal literal] blank.read (\_ => Parts [literal] [] [] Nothing)


parseParam : FromParam a => String -> String -> Either String a
parseParam label raw = case fromParam raw of
    Nothing => Left ("Invalid " ++ label)
    Just value => Right value

||| Capture a named path segment as the specified type.
public export
pathParam : (a : Type) -> (FromParam a, ToParam a) => String -> Input (Arg a)
pathParam a name = MkInput [PathParam name (paramSchema {a})] consume
    (\value => Parts [toParam value] [] [] Nothing)
  where
    consume : List String -> Request -> Either String (a, List String)
    consume [] _ = Left ("Missing path parameter: " ++ name)
    consume (raw :: rest) _ = do
        value <- parseParam ("path parameter: " ++ name) raw
        Right (value, rest)

||| Infer the capture type from the expected input type.
public export
path : {a : Type} -> (FromParam a, ToParam a) => String -> Input (Arg a)
path {a} = pathParam a

||| Capture a named path segment as a string.
public export
str : String -> Input (Arg String)
str = path

||| Capture a named path segment as a natural number.
public export
nat : String -> Input (Arg Nat)
nat = path

||| Convert an input in both directions using a pair of inverse functions.
public export
imap : (a -> b) -> (b -> a) -> Input (Arg a) -> Input (Arg b)
imap forward backward input = MkInput input.parts consume (input.write . backward)
  where
    consume : List String -> Request -> Either String (b, List String)
    consume captures req = do
        (value, rest) <- input.read captures req
        Right (forward value, rest)

||| Describe an optional query parameter that may occur at most once.
public export
queryOpt : (a : Type) -> (FromParam a, ToParam a) => String -> Input (Arg (Maybe a))
queryOpt a name = MkInput [QueryParam name False (paramSchema {a})] consume emit
  where
    consume : List String -> Request -> Either String (Maybe a, List String)
    consume captures req = case map snd (filter ((== name) . fst) req.query) of
        [] => Right (Nothing, captures)
        [[raw]] => do
            value <- parseParam ("query parameter: " ++ name) raw
            Right (Just value, captures)
        [[]] => Left ("Missing query parameter value: " ++ name)
        _ => Left ("Repeated query parameter: " ++ name)

    emit : Maybe a -> Pieces
    emit Nothing = blank.write ()
    emit (Just value) = Parts [] [(name, toParam value)] [] Nothing

||| Describe a required query parameter that must occur exactly once.
public export
queryParam : (a : Type) -> (FromParam a, ToParam a) => String -> Input (Arg a)
queryParam a name = MkInput [QueryParam name True (paramSchema {a})] consume (opt.write . Just)
  where
    opt : Input (Arg (Maybe a))
    opt = queryOpt a name

    consume : List String -> Request -> Either String (a, List String)
    consume captures req = do
        (Just value, rest) <- opt.read captures req | _ => Left ("Missing query parameter: " ++ name)
        Right (value, rest)

||| Use and document a default for an absent query parameter.
public export
queryOr : (a : Type) -> (FromParam a, ToParam a) => String -> a -> Input (Arg a)
queryOr a name fallback =
    let schema = case paramSchema {a} of
            JObject fields => JObject (("default", paramValue fallback) :: fields)
            other => other in
    { parts := [QueryParam name False schema] }
        (imap (fromMaybe fallback) Just (queryOpt a name))

||| Describe a value using a set of query parameters.
public export
interface HasQuery a where
    constructor MkQuery
    ||| Infer the query record from the expected input type.
    queryFields : Input (Arg a)

||| Use a record as the query input for an endpoint.
public export
query : (a : Type) -> HasQuery a => Input (Arg a)
query a = queryFields {a}

||| Explicit alias for `query`.
public export
queryRecord : (a : Type) -> HasQuery a => Input (Arg a)
queryRecord = query

||| Require a single header, matching its name case-insensitively.
public export
requestHeader : (a : Type) -> (FromParam a, ToParam a) => String -> Input (Arg a)
requestHeader a name = MkInput [HeaderParam name (paramSchema {a})] consume
    (\value => Parts [] [] [(name, toParam value)] Nothing)
  where
    consume : List String -> Request -> Either String (a, List String)
    consume captures req = case filter (\(key, _) => toLower key == toLower name) req.headers of
        [] => Left ("Missing header: " ++ name)
        [(_, raw)] => do
            value <- parseParam ("header: " ++ name) raw
            Right (value, captures)
        _ => Left ("Repeated header: " ++ name)

||| Describe a JSON request body with an explicit schema.
public export
bodyJSON : (a : Type) -> (FromJSON a, ToJSON a) => JSON -> Input (Arg a)
bodyJSON a schema = MkInput [Body schema] consume
    (\value => Parts [] [] [] (Just (toJSON value)))
  where
    consume : List String -> Request -> Either String (a, List String)
    consume captures req = case decodeJSON req.body of
        Left err => Left (show err)
        Right value => Right (value, captures)

mergePieces : Pieces -> Pieces -> Pieces
mergePieces left right = Parts (left.segments ++ right.segments)
                               (left.params ++ right.params)
                               (left.headers ++ right.headers)
                               (left.payload <|> right.payload)

||| Combine inputs in order, omitting literal segments from the argument.
public export
pair : {l, r : Slot} -> Input l -> Input r -> Input (combine l r)
pair {l} {r} left right = MkInput (left.parts ++ right.parts) consume emit
  where
    joinValues : (x, y : Slot) -> Value x -> Value y -> Value (combine x y)
    joinValues Skip _ _ b = b
    joinValues (Arg _) Skip a _ = a
    joinValues (Arg _) (Arg _) a b = (a, b)

    splitValues : (x, y : Slot) -> Value (combine x y) -> (Value x, Value y)
    splitValues Skip _ b = ((), b)
    splitValues (Arg _) Skip a = (a, ())
    splitValues (Arg _) (Arg _) ab = ab

    consume : List String -> Request -> Either String (Value (combine l r), List String)
    consume captures req = do
        (a, rest) <- left.read captures req
        (b, remaining) <- right.read rest req
        Right (joinValues l r a b, remaining)

    emit : Value (combine l r) -> Pieces
    emit value = let (a, b) = splitValues l r value in
        mergePieces (left.write a) (right.write b)

public export infixl 6 </>

||| Compose request inputs from left to right.
public export
(</>) : {l, r : Slot} -> Input l -> Input r -> Input (combine l r)
(</>) = pair

||| Use a type's codecs and schema for a JSON request body.
public export
jsonInput : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => Input (Arg a)
jsonInput a = bodyJSON a (schemaOf a)
