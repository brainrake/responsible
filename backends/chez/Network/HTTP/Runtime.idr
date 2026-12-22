module Network.HTTP.Runtime

import Data.Buffer
import Network.Socket
import System.Concurrency

||| Run eight workers, each repeatedly serving one connection.
export
runWorkers : IO () -> IO ()
runWorkers serveOne = do
    for_ [1..7] $ \_ => fork worker
    worker
  where
    worker : IO ()
    worker = do
        serveOne
        worker

||| Allocate a lock when request handlers can run concurrently.
export
newLock : IO (Maybe (IO (), IO ()))
newLock = do
    lock <- makeMutex
    pure (Just (mutexAcquire lock, mutexRelease lock))

-- Linux SO_RCVTIMEO and SO_SNDTIMEO use a pair of native longs (struct timeval).
%foreign """
    scheme,chez:(lambda (fd seconds)
      (case (machine-type)
        [(ta6le tarm64le)
         (let ([tv (make-bytevector 16 0)]
               [setopt (foreign-procedure "setsockopt" (int int int u8* int) int)])
           (bytevector-s64-native-set! tv 0 seconds)
           (if (zero? (setopt fd 1 20 tv 16)) (setopt fd 1 21 tv 16) -1))]
        [else 0]))
    """
prim__timeout : Int -> Int -> PrimIO Int

||| Accept a connection with idle read and write limits on supported Linux targets.
export
acceptClient : Socket -> IO (Either SocketError (Socket, SocketAddress))
acceptClient server = do
    Right client@(sock, _) <- accept server | Left err => pure (Left err)
    0 <- primIO (prim__timeout sock.descriptor 5)
        | _ => do
            err <- getErrno
            close sock
            pure (Left err)
    pure (Right client)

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
