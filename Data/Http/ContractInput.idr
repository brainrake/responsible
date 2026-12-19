module Data.Http.ContractInput

import public Data.Http.Contract
import public Data.Http.Codec
import Data.Http.Header
import Data.Http.Request
import Data.List
import Data.Maybe
import Data.String

public export
interface ToParam a where
    toParam : a -> String
    paramSchema : JSON
    paramValue : a -> JSON
    paramValue = JString . toParam

public export
ToParam String where
    toParam = id
    paramSchema = JObject [("type", JString "string")]

public export
ToParam Nat where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject
        [ ("type", JString "integer")
        , ("minimum", JNumber 0)
        ]

public export
ToParam Int where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject [("type", JString "integer")]

public export
ToParam Integer where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject [("type", JString "integer")]

public export
ToParam Bool where
    toParam True = "true"
    toParam False = "false"
    paramValue = JBoolean
    paramSchema = JObject [("type", JString "boolean")]

public export
blank : Input Skip
blank = MkInput [] (\captures, _ => Right ((), captures)) (\_ => Parts [] [] [] Nothing)

public export
s : String -> Input Skip
s literal = MkInput [Literal literal] blank.read (\_ => Parts [literal] [] [] Nothing)


parseParam : FromParam a => String -> String -> Either String a
parseParam label raw = case fromParam raw of
    Nothing => Left ("Invalid " ++ label)
    Just value => Right value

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

-- An expected input type can determine the capture. In an untyped route
-- the capture itself supplies the type, e.g. str "slug" or nat "id".
public export
path : {a : Type} -> (FromParam a, ToParam a) => String -> Input (Arg a)
path {a} = pathParam a

public export
str : String -> Input (Arg String)
str = path

public export
nat : String -> Input (Arg Nat)
nat = path

public export
imap : (a -> b) -> (b -> a) -> Input (Arg a) -> Input (Arg b)
imap forward backward input = MkInput input.parts consume (input.write . backward)
  where
    consume : List String -> Request -> Either String (b, List String)
    consume captures req = do
        (value, rest) <- input.read captures req
        Right (forward value, rest)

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

public export
queryOr : (a : Type) -> (FromParam a, ToParam a) => String -> a -> Input (Arg a)
queryOr a name fallback =
    let schema = case paramSchema {a} of
            JObject fields => JObject (("default", paramValue fallback) :: fields)
            other => other in
    { parts := [QueryParam name False schema] }
        (imap (fromMaybe fallback) Just (queryOpt a name))

public export
interface HasQuery a where
    constructor MkQuery
    queryFields : Input (Arg a)

public export
query : (a : Type) -> HasQuery a => Input (Arg a)
query a = queryFields {a}

public export
queryRecord : (a : Type) -> HasQuery a => Input (Arg a)
queryRecord = query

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

public export
(</>) : {l, r : Slot} -> Input l -> Input r -> Input (combine l r)
(</>) = pair
