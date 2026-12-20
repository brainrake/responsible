module Control.App.Http.Route

import Data.List
import Data.String.Parser
import Data.String
import Data.Http.Header
import Data.Http.Method
import Data.Http.Request
import Data.Http.Response
import Control.App
import Control.App.Context
import Control.App.Http.Api
import Control.App.Console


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
Exception NoRoute e => Semigroup (Api e) where
    a <+> b = catch a $ \first =>
        catch b $ \second => throw (mergeMiss first second)


public export
Exception NoRoute e => Monoid (Api e) where
    neutral = throw MkNoRoute


||| Try routes in order until one handles the request.
export
concat : Exception NoRoute e =>
    List (Api e) -> Api e
concat apis =
    foldr (<+>) (throw MkNoRoute) apis


||| Turn unmatched paths into 404 and method mismatches into 405 with `Allow`.
export
handleNoRoute : Api (NoRoute :: e) -> Api e
handleNoRoute api =
    handle api pure $ \miss => case miss of
        MkNoRoute => pure notFound
        WrongMethod ms => pure $ setResponseHeader
            ("Allow", joinBy ", " (nub (map show ms))) methodNotAllowed


||| Run a handler with the request and a fresh route state.
export
router :
    Request ->
    (Has [Context Request, State Route String ] e => Api (NoRoute :: e)) ->
    Api e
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
    String -> String -> Api e -> Api e
within previous part api = do
    put Route (previous ++ "/" ++ part)
    catch api $ \miss => do
        put Route previous
        throw (the NoRoute miss)


||| Match a literal path segment and backtrack if the nested handler misses.
export
route : Routing e => String -> Api e -> Api e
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
routes : Routing e => String -> List (Api e) -> Api e
routes str as =
    route str $ concat as


||| Pass one raw path segment to a handler without percent-decoding it.
export
param : Routing e => (String -> Api e) -> Api e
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
    Method -> Api e -> (Exception NoRoute e => Api e)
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
    Api e -> (Exception NoRoute e => Api e)
get =
    method Get


||| Match POST at the end of the path.
export
post : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
post =
    method Post


||| Match PUT at the end of the path.
export
put : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
put =
    method Put


||| Match DELETE at the end of the path.
export
delete : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
delete =
    method Delete
