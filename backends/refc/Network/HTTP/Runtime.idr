module Network.HTTP.Runtime

import Data.Buffer
import Network.FFI
import Network.Socket

||| Serve one connection at a time using blocking sockets.
export
runWorkers : IO () -> IO ()
runWorkers serveOne = do
    serveOne
    runWorkers serveOne

export
newLock : IO (Maybe (IO (), IO ()))
newLock = pure Nothing

export
acceptClient : Socket -> IO (Either SocketError (Socket, SocketAddress))
acceptClient = accept

-- Idris 0.8's Network.FFI adds a send flags argument absent from idris_net.h.
%foreign "C:idrnet_send_bytes, libidris2_support, idris_net.h"
prim__sendBytes : Int -> Buffer -> Int -> PrimIO Int

export
sendBytes : Socket -> Buffer -> Int -> IO Int
sendBytes sock buf n = primIO $ prim__sendBytes sock.descriptor buf n

export
recvBytes : Socket -> Buffer -> Int -> IO Int
recvBytes sock buf n = primIO $ prim__idrnet_recv_bytes sock.descriptor buf n 0
