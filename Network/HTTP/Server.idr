module Network.HTTP.Server

import public Network.HTTP.Route
import public Network.Address
import public Control.App.Log
import Control.App.Console
import Network.HTTP.Wire
import Data.String

handle :
    Socket ->
    SocketAddress ->
    (Has [Context Request, State Route String, CanIO, Log] e => Application (NoRoute :: e)) ->
    (CanIO e => App e ())
handle sock addr api = do
    Right request <- primIO $ receiveRequest sock
    | Left err => primIO $ putStrLn $ "Error receiving request: " ++ err
    response <- withLogger Prelude.putStrLn (router request api)
    let responseStr = encodeResponse $ setResponseHeader ("Connection", "close") response
    Right () <- primIO $ sendAll sock responseStr
    | Left err => primIO $ putStrLn err
    putStrLn $ show addr ++ " " ++ request.path ++ " " ++ show request.method ++ " " ++ show response.code


loop :
    Socket ->
    (forall e1. Has [Context Request, State Route String, CanIO, Log] e1 => Application (NoRoute :: e1)) ->
    (CanIO e2 => App {l=MayThrow} e2 ())
loop listenSock api = do
    Right (sock, addr) <- primIO $ accept listenSock
    | Left err => primIO $ putStrLn ("Error accepting socket: " ++ show err)
    handle sock addr api
    primIO $ close sock
    loop listenSock api


tryServe :
    Int ->
    NetworkAddress ->
    (forall e1. Has [Context Request, State Route String, CanIO, Log] e1 => Application (NoRoute :: e1)) ->
    (CanIO e2 => App {l=MayThrow} e2 ())
tryServe tries (addr, port) api =
    if not (tries >= 0) then
        putStrLn $ "Error creating socket."
    else do
        Right sock <- primIO $ socket AF_INET Stream 0
        | Left err => do
            putStrLn $ "Port " ++ show port ++ "Error creating socket: " ++ show err
            tryServe (tries - 1) (addr, port + 1) api
        0 <- primIO $ bind sock (Just addr) port
        | n => do
            putStrLn $ "Error binding socket. errno=" ++ show n
            primIO $ close sock
            tryServe (tries - 1) (addr, port + 1) api
        0 <- primIO $ Network.Socket.listen sock
        | n => do
            putStrLn $ "Error listening on socket. errno=" ++ show n
            primIO $ close sock
            tryServe (tries - 1) (addr, port + 1) api
        putStrLn $ "Listening on http://" ++ show addr ++ ":" ++ show port ++ "/"
        loop sock api
        primIO $ close sock


||| Run a sequential HTTP development server, trying higher ports if needed.
export
listen :
    NetworkAddress ->
    (forall e1. Has [Context Request, State Route String, CanIO, Log] e1 => Application (NoRoute :: e1)) ->
    (CanIO e2 => App {l=MayThrow} e2 ())
listen addr api =
    tryServe 10 addr api
