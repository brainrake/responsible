module Network.HTTP.Native

import Network.Address
import Network.HTTP.Types
import Network.HTTP.Wire
import Network.Socket.Raw
import System
import System.File

||| Handle one request and signal that the connection will close.
export
serveRequest : (Request -> IO Response) -> Socket -> SocketAddress -> IO ()
serveRequest app sock addr = do
    Right req <- receiveRequest sock
        | Left err => putStrLn ("Error receiving request: " ++ err)
    response <- app req
    let reply = setResponseHeader ("Connection", "close") response
    Right () <- sendAll sock (encodeResponse reply)
        | Left err => putStrLn err
    putStrLn $ show addr ++ " " ++ req.path ++ " " ++ show req.method ++ " " ++ show response.code

||| Accept connections and close each socket after its handler returns.
export
acceptLoop : Socket -> (Socket -> SocketAddress -> IO ()) -> IO ()
acceptLoop server handle = do
    Right (sock, addr) <- accept server
        | Left err => do
            putStrLn ("Error accepting socket: " ++ show err)
            usleep 100000
            acceptLoop server handle
    handle sock addr
    close sock
    acceptLoop server handle

||| Bind a native listener, trying up to ten higher ports if needed.
export
listenOn : NetworkAddress -> (Socket -> IO ()) -> IO ()
listenOn (host, port) run = start port
  where
    start : Int -> IO ()
    start candidate = do
        Right sock <- socket AF_INET Stream 0
            | Left err => putStrLn ("Error creating socket: " ++ show err)
        0 <- bind sock (Just host) candidate
            | err => do
                close sock
                if candidate < port + 10 && candidate < 65535 then start (candidate + 1)
                    else putStrLn ("Error binding socket. errno=" ++ show err)
        0 <- listen sock
            | err => do
                close sock
                putStrLn ("Error listening on socket. errno=" ++ show err)
        bound <- getSockPort sock
        putStrLn $ "Listening on http://" ++ show host ++ ":" ++ show bound ++ "/"
        fflush stdout
        run sock
        close sock
