module Network.HTTP.Transport

import Network.Address
import Network.HTTP.Types
import Network.HTTP.Wire
import Network.Socket.Raw

||| Serve one HTTP request per connection using native sockets.
export
serve : NetworkAddress -> (Request -> IO Response) -> IO ()
serve (host, port) app = start port
  where
    handle : Socket -> SocketAddress -> IO ()
    handle sock addr = do
        Right req <- receiveRequest sock
            | Left err => putStrLn ("Error receiving request: " ++ err)
        response <- app req
        let reply = setResponseHeader ("Connection", "close") response
        Right () <- sendAll sock (encodeResponse reply)
            | Left err => putStrLn err
        putStrLn $ show addr ++ " " ++ req.path ++ " " ++ show req.method ++ " " ++ show response.code

    loop : Socket -> IO ()
    loop server = do
        Right (sock, addr) <- accept server
            | Left err => putStrLn ("Error accepting socket: " ++ show err)
        handle sock addr
        close sock
        loop server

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
        loop sock
        close sock
