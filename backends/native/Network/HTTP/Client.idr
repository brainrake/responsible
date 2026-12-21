module Network.HTTP.Client

import public Network.HTTP.Client.Core
import Network.HTTP.Wire

||| Connect over plain HTTP to an IPv4 address and port.
export
http : NetworkAddress -> Client
http = fromTransport . exchange
