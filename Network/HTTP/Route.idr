module Network.HTTP.Route

import public Network.HTTP.Middleware
import public Data.JSON
import public Web.Param
import Data.List
import Data.Maybe
import Data.String.Parser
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


public export
Exception NoRoute e => Semigroup (Application e) where
    a <+> b = catch a $ \first =>
        catch b $ \second => throw (mergeMiss first second)


public export
Exception NoRoute e => Monoid (Application e) where
    neutral = throw MkNoRoute


||| Try routes in order until one handles the request.
export
concat : Exception NoRoute e =>
    List (Application e) -> Application e
concat apis =
    foldr (<+>) (throw MkNoRoute) apis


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
    (Has [Context Request, State Route String ] e => Application (NoRoute :: e)) ->
    Application e
router request api =
    newContext request $ new {tag=Route} "" $ handleNoRoute $ api


||| Read the current request.
export
getRequest : Context Request e =>
    App e Request
getRequest =
    getContext Request


||| Read the path prefix matched so far.
export
getRoute : State Route String e =>
    App e String
getRoute =
    get Route


-- Route state is shared by alternatives. Restore it before propagating a miss.
within : Has [ State Route String, Exception NoRoute ] e =>
    String -> String -> Application e -> Application e
within previous part api = do
    put Route (previous ++ "/" ++ part)
    catch api $ \miss => do
        put Route previous
        throw (the NoRoute miss)


||| Match a literal path segment and backtrack if the nested handler misses.
export
route : Routing e => String -> Application e -> Application e
route urlPart api = do
    request <- getRequest
    route <- getRoute
    let rest = strSubstr (strLength route) (strLength request.path) request.path
    let part = "/" ++ urlPart
    let True = rest == part || isPrefixOf (part ++ "/") rest
    | _ => throw MkNoRoute
    within route urlPart api


||| Try alternatives under a common literal path segment.
export
routes : Routing e => String -> List (Application e) -> Application e
routes str as =
    route str $ concat as


||| Pass one raw path segment to a handler without percent-decoding it.
export
param : Routing e => (String -> Application e) -> Application e
param f = do
    request <- getRequest
    route <- getRoute
    let rest = strSubstr (strLength route) (strLength request.path) request.path
    let parser = char '/' *> takeWhile1 (/= '/')
    let Right (param, len) = parse parser rest
    | _ => throw MkNoRoute
    within route param (f param)


||| Require an exact path and method match.
export
method : Has [Context Request, State Route String] e =>
    Method -> Application e -> (Exception NoRoute e => Application e)
method m api = do
    request <- getRequest
    route <- getRoute
    let True = request.path == route || (route == "" && request.path == "/")
    | _ => throw MkNoRoute
    let True = request.method == m
    | _ => throw (WrongMethod [m])
    api


||| Match GET at the end of the path.
export
get : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
get =
    method Get


||| Match POST at the end of the path.
export
post : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
post =
    method Post


||| Match PUT at the end of the path.
export
put : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
put =
    method Put


||| Match DELETE at the end of the path.
export
delete : Has [Context Request, State Route String] e =>
    Application e -> (Exception NoRoute e => Application e)
delete =
    method Delete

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
    req <- getRequest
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
textBody handler = do
    req <- getRequest
    handler req.body

||| Parse a required header or return 400.
export
requireHeader : (Context Request e, FromParam a) => String -> (a -> Application e) -> Application e
requireHeader name handler = do
    req <- getRequest
    case lookupHeader name req.headers >>= fromParam of
        Nothing => pure (invalid ("Missing or invalid header: " ++ name))
        Just value => handler value

||| Parse an optional query value, rejecting invalid or repeated values.
export
optionalQuery : (Context Request e, FromParam a) => String -> (Maybe a -> Application e) -> Application e
optionalQuery name handler = do
    req <- getRequest
    case lookup name req.query of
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
