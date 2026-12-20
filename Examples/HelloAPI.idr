module Examples.HelloAPI

import Responsible
import Responsible.API.Literals

%language ElabReflection

public export
endpoints : API
endpoints = "hello" </>
    [ GET (text 200)
    , "post-here" </> POST {name = "postHere"} () (text 200)
    , str "name" </> GET (text 200)
    ]

server : ServerSpec
server = Public "Hello" `{endpoints}

%runElab declareAPI server

getHello = pure ("Hello, Http! " ++ (context Request).path)
postHere = getHello
getHelloByName name = pure ("Hello, " ++ name ++ "!")

%runElab exportAPI "api" server

main : IO ()
main = run $ listen "127.0.0.1:8000" api
