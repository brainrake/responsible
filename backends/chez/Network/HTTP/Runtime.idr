module Network.HTTP.Runtime

import Data.Buffer
import Network.Socket

%foreign "scheme,chez:lock-object"
prim__pin : Buffer -> PrimIO ()

%foreign "scheme,chez:unlock-object"
prim__unpin : Buffer -> PrimIO ()

-- Keep the buffer stationary while the blocking call allows GC.
pinned : Buffer -> IO a -> IO a
pinned buf action = do
    primIO (prim__pin buf)
    result <- action
    primIO (prim__unpin buf)
    pure result

%foreign "C__collect_safe:idrnet_send_bytes, libidris2_support, idris_net.h"
prim__sendBytes : Int -> Buffer -> Int -> PrimIO Int

%foreign "C__collect_safe:idrnet_recv_bytes, libidris2_support, idris_net.h"
prim__recvBytes : Int -> Buffer -> Int -> Int -> PrimIO Int

||| Write up to the requested number of bytes.
export
sendBytes : Socket -> Buffer -> Int -> IO Int
sendBytes sock buf n = pinned buf $ primIO $ prim__sendBytes sock.descriptor buf n

||| Read up to the requested number of bytes.
export
recvBytes : Socket -> Buffer -> Int -> IO Int
recvBytes sock buf n = pinned buf $ primIO $ prim__recvBytes sock.descriptor buf n 0
