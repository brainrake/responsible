module Examples.HelloAPI

import Responsible
import Responsible.API.Literals

%language ElabReflection

public export
endpoints : API
endpoints = "hello" </>
    [ GET "hello" (text 200)
    , "post-here" </> POST "postHere" () (text 200)
    , str "name" </> GET "greet" (text 200)
    ]

server : ServerSpec
server = Public "Hello" `{endpoints}

%runElab declareAPI server

hello = pure ("Hello, Http! " ++ (context Request).path)
postHere = hello
greet name = pure ("Hello, " ++ name ++ "!")

%runElab exportAPI "api" server

main : IO ()
main = run $ listen "127.0.0.1:8000" api
