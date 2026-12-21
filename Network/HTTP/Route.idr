module Network.HTTP.Route

import public Network.HTTP.Middleware
import public Data.JSON
import public Web.Param
import Data.List
import Data.Maybe
import Data.String

||| State tag for the matched path prefix.
public export
data Route : Type where

||| A path miss or a method mismatch with the allowed methods.
public export
data NoRoute = MkNoRoute | WrongMethod (List Method)

||| Request context, path state and backtracking for HTTP routes.
public export
0 Routing : List Error -> Type
Routing = Has [Context Request, State Route String, Exception NoRoute]

mergeMiss : NoRoute -> NoRoute -> NoRoute
mergeMiss MkNoRoute other = other
mergeMiss other MkNoRoute = other
mergeMiss (WrongMethod xs) (WrongMethod ys) = WrongMethod (xs ++ ys)

export
Exception NoRoute e => Semigroup (Application e) where
    a <+> b = catch a $ \first =>
        catch b $ \second => throw (mergeMiss first second)

export
Exception NoRoute e => Monoid (Application e) where
    neutral = throw MkNoRoute

||| Try routes in order until one handles the request.
export
concat : Exception NoRoute e => List (Application e) -> Application e
concat = foldr (<+>) neutral

||| Turn unmatched paths into 404 and method mismatches into 405 with `Allow`.
export
handleNoRoute : Application (NoRoute :: e) -> Application e
handleNoRoute api =
    handle api pure $ \miss => case miss of
        MkNoRoute => pure notFound
        WrongMethod ms => pure $ setResponseHeader
            ("Allow", joinBy ", " (nub (map show ms))) methodNotAllowed

||| Run a handler with the request and a fresh route state.
export
router :
    Request ->
    (Has [Context Request, State Route String] e => Application (NoRoute :: e)) ->
    Application e
router request api = newContext request $ new {tag=Route} "" $ handleNoRoute api

||| Read the path prefix matched so far.
export
getRoute : State Route String e => App e String
getRoute = get Route

-- Route state is shared by alternatives. Restore it before propagating a miss.
within : Has [State Route String, Exception NoRoute] e => String -> String -> Application e -> Application e
within previous next api = do
    put Route next
    catch api $ \miss => do
        put Route previous
        throw (the NoRoute miss)

||| Match a literal path segment and backtrack if the nested handler misses.
export
route : Routing e => String -> Application e -> Application e
route part api = do
    previous <- getRoute
    let next = previous ++ "/" ++ part
    let path = (context Request).path
    unless (path == next || isPrefixOf (next ++ "/") path) (throw MkNoRoute)
    within previous next api

||| Try alternatives under a common literal path segment.
export
routes : Routing e => String -> List (Application e) -> Application e
routes part apis = route part (concat apis)

||| Pass one raw path segment to a handler without percent-decoding it.
export
param : Routing e => (String -> Application e) -> Application e
param handler = do
    previous <- getRoute
    let path = (context Request).path
    let Just ('/', rest) = strUncons (strSubstr (strLength previous) (strLength path) path)
        | _ => throw MkNoRoute
    let (part, _) = break (== '/') rest
    when (part == "") (throw MkNoRoute)
    within previous (previous ++ "/" ++ part) (handler part)

||| Require an exact path and method match.
export
method : Has [Context Request, State Route String] e =>
    Method -> Application e -> (Exception NoRoute e => Application e)
method m api = do
    let request = context Request
    matched <- getRoute
    unless (request.path == matched || (matched == "" && request.path == "/")) (throw MkNoRoute)
    unless (request.method == m) (throw (WrongMethod [m]))
    api

||| Match GET at the end of the path.
export
get : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
get = method Get

||| Match POST at the end of the path.
export
post : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
post = method Post

||| Match PUT at the end of the path.
export
put : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
put = method Put

||| Match DELETE at the end of the path.
export
delete : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
delete = method Delete

invalid : String -> Response
invalid msg = badRequest (JObject [("error", JString msg)])

||| Recognize JSON and application subtypes ending in `+json`.
export
acceptsJSON : Headers -> Bool
acceptsJSON headers = case lookupHeader "Content-Type" headers of
    Nothing => False
    Just media => let mime = toLower (trim (fst (break (== ';') media))) in
        mime == "application/json" || (isPrefixOf "application/" mime && isSuffixOf "+json" mime)

||| Decode a JSON body or return 415 for the media type or 400 for invalid input.
export
jsonBody : Context Request e => (a : Type) -> FromJSON a => (a -> Application e) -> Application e
jsonBody a handler = do
    let req = context Request
    let True = acceptsJSON req.headers
        | False => pure unsupportedMediaType
    let Right value = the (Either DecodeError a) (decodeJSON req.body)
        | Left err => pure (invalid (show err))
    handler value

||| Decode one path segment, trying the next route if parsing fails.
export
capture : Routing e => (a : Type) -> FromParam a => (a -> Application e) -> Application e
capture a handler = param $ \raw => case fromParam (decodeSegment raw) of
    Nothing => throw MkNoRoute
    Just value => handler value

||| Pass the raw request body to a handler.
export
textBody : Context Request e => (String -> Application e) -> Application e
textBody handler = handler (context Request).body

||| Parse a required header or return 400.
export
requireHeader : (Context Request e, FromParam a) => String -> (a -> Application e) -> Application e
requireHeader name handler =
    case lookupHeader name (context Request).headers >>= fromParam of
        Nothing => pure (invalid ("Missing or invalid header: " ++ name))
        Just value => handler value

||| Parse an optional query value, rejecting invalid or repeated values.
export
optionalQuery : (Context Request e, FromParam a) => String -> (Maybe a -> Application e) -> Application e
optionalQuery name handler =
    case lookup name (context Request).query of
        Nothing => handler Nothing
        Just [raw] => case fromParam raw of
            Nothing => pure (invalid ("Invalid query parameter: " ++ name))
            Just value => handler (Just value)
        Just _ => pure (invalid ("Repeated query parameter: " ++ name))

||| Require exactly one valid value for a query key.
export
query : (Context Request e, FromParam a) => String -> (a -> Application e) -> Application e
query name handler = optionalQuery name $ \value => case value of
    Nothing => pure (invalid ("Missing query parameter: " ++ name))
    Just x => handler x

||| Use the fallback only when the query key is absent.
export
queryDefault : (Context Request e, FromParam a) => String -> a -> (a -> Application e) -> Application e
queryDefault name fallback handler = optionalQuery name (handler . fromMaybe fallback)
