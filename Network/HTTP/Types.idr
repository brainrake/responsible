||| HTTP messages and their wire representations, independent of transport.
module Network.HTTP.Types

import public Network.HTTP.Method
import public Network.HTTP.Header
import public Network.HTTP.Request
import public Network.HTTP.Response

||| Maximum request body size in bytes across HTTP transports.
export
maxBody : Int
maxBody = 8388608
