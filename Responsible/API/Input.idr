module Responsible.API.Input

import public Network.HTTP.Types
import public Data.JSON.Schema
import public Web.Param
import public Data.List.Quantifiers
import Data.List
import Data.Maybe
import Data.String

||| Curry the input types in route order.
public export
Function : List Type -> Type -> Type
Function [] result = result
Function (a :: xs) result = a -> Function xs result

||| Collect curried arguments into a heterogeneous list.
export
curryArgs : (xs : List Type) -> (HList xs -> b) -> Function xs b
curryArgs [] f = f []
curryArgs (_ :: xs) f = \x => curryArgs xs (\rest => f (x :: rest))

||| A literal, parameter, header or body in a request description.
public export
data Part = Literal String | PathParam String JSON | QueryParam String Bool JSON
          | HeaderParam String JSON | Body JSON

||| Request components before URL and body encoding.
public export
record Parts where
    constructor MkParts
    segments : List String
    params : List (String, String)
    headers : Headers
    payload : Maybe JSON

||| A request description with matching server and client conversions.
public export
record Input (args : List Type) where
    constructor MkInput
    parts : List Part
    ||| Each path argument's index and the number of parts through its capture.
    pathArgs : List (Nat, Nat)
    ||| Decode captures and request data, returning any unused captures.
    read : List String -> Request -> Either String (HList args, List String)
    ||| Encode the arguments as request components.
    write : HList args -> Parts

||| Match no additional input and supply no argument.
public export
blank : Input []
blank = MkInput [] [] (\captures, _ => Right ([], captures)) (\_ => MkParts [] [] [] Nothing)

||| Match a literal path segment without adding an argument.
public export
segment : String -> Input []
segment literal = MkInput [Literal literal] [] blank.read (\_ => MkParts [literal] [] [] Nothing)

parseParam : FromParam a => String -> String -> Either String a
parseParam label raw = case fromParam raw of
    Nothing => Left ("Invalid " ++ label)
    Just value => Right value

||| Capture a named path segment as the specified type.
public export
capture : (a : Type) -> (FromParam a, ToParam a) => String -> Input [a]
capture a name = MkInput [PathParam name (paramSchema {a})] [(0, 1)] consume
    (\[value] => MkParts [toParam value] [] [] Nothing)
  where
    consume : List String -> Request -> Either String (HList [a], List String)
    consume [] _ = Left ("Missing path parameter: " ++ name)
    consume (raw :: rest) _ = do
        value <- parseParam ("path parameter: " ++ name) raw
        Right ([value], rest)

||| Infer the capture type from the expected input type.
public export
path : {a : Type} -> (FromParam a, ToParam a) => String -> Input [a]
path {a} = capture a

||| Capture a named path segment as a string.
public export
str : String -> Input [String]
str = path

||| Capture a named path segment as a natural number.
public export
nat : String -> Input [Nat]
nat = path

||| Regroup inputs into ordinary arguments without assuming a correspondence to captures.
public export
imap : (HList xs -> HList ys) -> (HList ys -> HList xs) -> Input xs -> Input ys
imap forward backward input = MkInput input.parts [] consume (input.write . backward)
  where
    consume : List String -> Request -> Either String (HList ys, List String)
    consume captures req = do
        (value, rest) <- input.read captures req
        Right (forward value, rest)

||| Describe an optional query parameter that may occur at most once.
public export
queryOpt : (a : Type) -> (FromParam a, ToParam a) => String -> Input [Maybe a]
queryOpt a name = MkInput [QueryParam name False (paramSchema {a})] [] consume emit
  where
    consume : List String -> Request -> Either String (HList [Maybe a], List String)
    consume captures req = case map snd (filter ((== name) . fst) req.query) of
        [] => Right ([Nothing], captures)
        [[raw]] => do
            value <- parseParam ("query parameter: " ++ name) raw
            Right ([Just value], captures)
        [[]] => Left ("Missing query parameter value: " ++ name)
        _ => Left ("Repeated query parameter: " ++ name)

    emit : HList [Maybe a] -> Parts
    emit [Nothing] = blank.write []
    emit [Just value] = MkParts [] [(name, toParam value)] [] Nothing

||| Describe a required query parameter that must occur exactly once.
public export
queryParam : (a : Type) -> (FromParam a, ToParam a) => String -> Input [a]
queryParam a name = MkInput [QueryParam name True (paramSchema {a})] [] consume (\[v] => opt.write [Just v])
  where
    opt : Input [Maybe a]
    opt = queryOpt a name

    consume : List String -> Request -> Either String (HList [a], List String)
    consume captures req = do
        ([Just value], rest) <- opt.read captures req | _ => Left ("Missing query parameter: " ++ name)
        Right ([value], rest)

||| Use and document a default for an absent query parameter.
public export
queryOr : (a : Type) -> (FromParam a, ToParam a) => String -> a -> Input [a]
queryOr a name fallback =
    let schema = case paramSchema {a} of
            JObject fields => JObject (("default", paramValue fallback) :: fields)
            other => other in
    { parts := [QueryParam name False schema] }
        (imap {ys = [a]} (\[v] => [fromMaybe fallback v]) (\[v] => [Just v]) (queryOpt a name))

||| Describe a value using a set of query parameters.
public export
interface HasQuery a where
    constructor MkQuery
    ||| Infer the query record from the expected input type.
    queryFields : Input [a]

||| Use a record as the query input for an endpoint.
public export
query : (a : Type) -> HasQuery a => Input [a]
query a = queryFields {a}

||| Require a single header, matching its name case-insensitively.
public export
header : (a : Type) -> (FromParam a, ToParam a) => String -> Input [a]
header a name = MkInput [HeaderParam name (paramSchema {a})] [] consume
    (\[value] => MkParts [] [] [(name, toParam value)] Nothing)
  where
    consume : List String -> Request -> Either String (HList [a], List String)
    consume captures req = case filter (\(key, _) => toLower key == toLower name) req.headers of
        [] => Left ("Missing header: " ++ name)
        [(_, raw)] => do
            value <- parseParam ("header: " ++ name) raw
            Right ([value], captures)
        _ => Left ("Repeated header: " ++ name)

||| Describe a JSON request body with an explicit schema.
public export
jsonBodyWith : (a : Type) -> (FromJSON a, ToJSON a) => JSON -> Input [a]
jsonBodyWith a schema = MkInput [Body schema] [] consume
    (\[value] => MkParts [] [] [] (Just (toJSON value)))
  where
    consume : List String -> Request -> Either String (HList [a], List String)
    consume captures req = case decodeJSON req.body of
        Left err => Left (show err)
        Right value => Right ([value], captures)

mergeParts : Parts -> Parts -> Parts
mergeParts left right =
    MkParts (left.segments ++ right.segments)
            (left.params ++ right.params)
            (left.headers ++ right.headers)
            (left.payload <|> right.payload)

||| Combine inputs, concatenating their arguments in route order.
public export
pair : {l : List Type} -> Input l -> Input r -> Input (l ++ r)
pair {l} left right = MkInput (left.parts ++ right.parts) (left.pathArgs ++ shifted) consume emit
  where
    shifted : List (Nat, Nat)
    shifted = [(length l + i, length left.parts + end) | (i, end) <- right.pathArgs]

    consume : List String -> Request -> Either String (HList (l ++ r), List String)
    consume captures req = do
        (a, rest) <- left.read captures req
        (b, remaining) <- right.read rest req
        Right (a ++ b, remaining)

    emit : HList (l ++ r) -> Parts
    emit values = let (a, b) = All.splitAt l values in
        mergeParts (left.write a) (right.write b)

public export infixr 6 </>

||| Compose request inputs from left to right.
public export
(</>) : {l : List Type} -> Input l -> Input r -> Input (l ++ r)
(</>) = pair

||| Use a type's codecs and schema for a JSON request body.
public export
jsonBody : (a : Type) -> (HasSchema a, FromJSON a, ToJSON a) => Input [a]
jsonBody a = jsonBodyWith a (schemaOf a)
