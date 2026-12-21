module Network.HTTP.Transport

import Network.Address
import Network.HTTP.Native
import Network.HTTP.Types
import System.Concurrency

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

||| Serve requests with eight workers sharing the listening socket.
export
serve : NetworkAddress -> (Request -> IO Response) -> IO ()
serve addr app = listenOn addr $ \server => do
    let loop = acceptLoop server handle
    for_ [1..7] $ \_ => fork loop
    loop
  where
    handle : Socket -> SocketAddress -> IO ()
    handle sock peer = do
        0 <- primIO (prim__timeout sock.descriptor 5)
            | _ => putStrLn "Cannot set socket timeout"
        serveRequest app sock peer

||| Allocate a lock when request handlers can run concurrently.
export
newLock : IO (Maybe (IO (), IO ()))
newLock = do
    lock <- makeMutex
    pure (Just (mutexAcquire lock, mutexRelease lock))
