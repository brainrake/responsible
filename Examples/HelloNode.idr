module Examples.HelloNode

import Http
import Control.App.Http.Server.Nodejs
import Examples.Hello

main : IO ()
main = nodeServer "127.0.0.1:8000" Examples.Hello.api
