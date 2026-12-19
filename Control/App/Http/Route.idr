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


--  tag for router state
public export
data Route : Type where


public export
data NoRoute = MkNoRoute | WrongMethod (List Method)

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


export
concat : Exception NoRoute e =>
    List (Api e) -> Api e
concat apis =
    foldr (<+>) (throw MkNoRoute) apis


export
handleNoRoute : Api (NoRoute :: e) -> Api e
handleNoRoute api =
    handle api pure $ \miss => case miss of
        MkNoRoute => pure notFound
        WrongMethod ms => pure $ setResponseHeader
            ("Allow", joinBy ", " (nub (map show ms))) methodNotAllowed


export
router :
    Request ->
    (Has [Context Request, State Route String ] e => Api (NoRoute :: e)) ->
    Api e
router request api =
    newContext request $ new {tag=Route} "" $ handleNoRoute $ api


export
getRequest : Context Request e =>
    App e Request
getRequest =
    getContext Request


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


export
route : Has [ Context Request, State Route String, Exception NoRoute ] e =>
    String -> Api e -> Api e
route urlPart api = do
    request <- getRequest
    route <- getRoute
    let rest = strSubstr (strLength route) (strLength request.path) request.path
    let part = "/" ++ urlPart
    let True = rest == part || isPrefixOf (part ++ "/") rest
    | _ => throw MkNoRoute
    within route urlPart api


export
routes : Has [ Context Request, State Route String, Exception NoRoute] e =>
    String -> List (Api e) -> Api e
routes str as =
    route str $ concat as


export
param : Has [ Context Request, State Route String, Exception NoRoute] e =>
    (String -> Api e) -> Api e
param f = do
    request <- getRequest
    route <- getRoute
    let rest = strSubstr (strLength route) (strLength request.path) request.path
    let parser = char '/' *> takeWhile1 (/= '/')
    let Right (param, len) = parse parser rest
    | _ => throw MkNoRoute
    within route param (f param)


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


export
get : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
get =
    method Get


export
post : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
post =
    method Post


export
put : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
put =
    method Put


export
delete : Has [Context Request, State Route String] e =>
    Api e -> (Exception NoRoute e => Api e)
delete =
    method Delete
