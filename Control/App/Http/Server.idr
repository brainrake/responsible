module Control.App.Http.Server

import Data.Maybe
import Data.String.Parser
import Data.String
import Data.Http.Encode
import Data.Http.Method
import Data.Http.Header
import Data.Http.Request
import Data.Http.Response
import Data.Http.NetworkAddress
import Control.App
import Control.App.Console
import Control.App.Context
import Control.App.Http.Route
import Control.App.Http.Api
import Network.Socket


-- help instance resoltuion for fork
%hint
export
PrimIO e =>PrimIO (e' :: e) where
    primIO = primIO
    primIO1 = primIO1
    fork = fork

recvRequest : PrimIO e => Socket -> String -> Int -> App e (Either String Request)
recvRequest sock str1 len1 = do
    Right (str2, len2) <- primIO $ recv sock 65536
    | Left err => do
        pure $ Left $ "Error receiving from socket: " ++ show err
    let (str, len) = (str1 ++ str2, len1 + len2)
    let True = "\r\n\r\n" `isInfixOf` str
    | _ =>  recvRequest sock str len
    let Right request = decodeRequest str
    | Left err => pure $ Left $ "Error parsing request: " ++ err
    let Just contentLengthStr = getHeader "Content-Length" request.headers
    | _ => do
        let "" = request.body
        | _ => pure $ Left "Content-Length header is missing but request body is not empty."
        pure $ Right request
    let Just contentLength = parsePositive contentLengthStr
    | _ => pure $ Left "Could not parse Content-Length header."
    let True = length request.body <= contentLength
    | _ => pure $ Left "Request body longer than value of Content-Length header."
    let True = length request.body == contentLength
    | _ => recvRequest sock str len
    pure $ Right request

handle :
    Socket ->
    SocketAddress ->
    (Has [ Context Request, State Route String, PrimIO ] e => Api (NoRoute :: e)) ->
    (PrimIO e => App e ())
handle sock addr api = do
    Right request <- recvRequest sock "" 0
    | Left err => do
        let response = badRequest err
        let responseStr = encodeResponse response
        Right _ <- primIO $ send sock responseStr
        | Left err => primIO $ putStrLn $ "Error sending on socket: " ++ show err
        primIO $ close sock
        putStrLn $ joinBy " " [show addr, "?", "?", show response.code ]

    response <- router request api
    let contentLength = strLength response.body
    let fullResponse = setResponseHeader ("Content-Length", show contentLength) response
    let responseStr = encodeResponse response
    Right _ <- primIO $ send sock responseStr
    | Left err => primIO $ putStrLn $ "Error sending on socket: " ++ show err
    primIO $ close sock
    putStrLn $ joinBy " " [show addr, show request.method, request.path, show response.code ]


loop :
    Socket ->
    (forall e1. Has [Context Request, State Route String, PrimIO ] e1 => Api (NoRoute :: e1)) ->
    (PrimIO e2 => App {l=MayThrow} e2 ())
loop listenSock api = do
    Right (sock, addr) <- primIO $ accept listenSock
    | Left err => primIO $ putStrLn ("Error accepting socket: " ++ show err)
    -- TODO
    -- fork $ handle sock addr api
    handle sock addr api
    loop listenSock api


tryServe :
    Int ->
    NetworkAddress ->
    (forall e1. Has [ Context Request, State Route String, PrimIO ] e1 => Api (NoRoute :: e1)) ->
    (PrimIO e2 => App {l=MayThrow} e2 ())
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
        0 <- primIO $ listen sock
        | n => do
            putStrLn $ "Error listening on socket. errno=" ++ show n
            primIO $ close sock
            tryServe (tries - 1) (addr, port + 1) api
        putStrLn $ "Listening on http://" ++ show addr ++ ":" ++ show port ++ "/"
        loop sock api
        primIO $ close sock


export
devServer :
    NetworkAddress  ->
    (forall e1. Has [ Context Request, State Route String, PrimIO ] e1 => Api (NoRoute :: e1)) ->
    (PrimIO e2 => App {l=MayThrow} e2 ())
devServer addr api =
    tryServe 10 addr api
