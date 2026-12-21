module Network.HTTP.Transport

import Network.Address
import Network.HTTP.Native
import Network.HTTP.Types

||| Serve one connection at a time using blocking sockets.
export
serve : NetworkAddress -> (Request -> IO Response) -> IO ()
serve addr app = listenOn addr $ \server => acceptLoop server (serveRequest app)

export
newLock : IO (Maybe (IO (), IO ()))
newLock = pure Nothing
