module Examples.HelloNode

import Network.HTTP
import Network.HTTP.Server.Nodejs
import Examples.Hello

main : IO ()
main = nodeServer "127.0.0.1:8000" Examples.Hello.api
