module Examples.HelloAPI

import Http
import Control.App.Http.Derive

%language ElabReflection

public export
contract : API
contract = group "hello"
    [ GET "hello" blank (textOutput 200)
    , POST "postHere" (s "post-here") (textOutput 200)
    , GET "greet" (str "name") (textOutput 200)
    ]

server : ServerSpec
server = PublicAPI "Hello" `{contract}

%runElab declareAPI server

hello = pure ("Hello, Http! " ++ (context Request).path)
postHere = hello
greet name = pure ("Hello, " ++ name ++ "!")

%runElab exportAPI "api" server

main : IO ()
main = run $ devServer "127.0.0.1:8000" api
