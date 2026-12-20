module Examples.HelloAPI

import Responsible

%language ElabReflection

public export
endpoints : API
endpoints = group "hello"
    [ GET "hello" blank (textOutput 200)
    , POST "postHere" (s "post-here") (textOutput 200)
    , GET "greet" (str "name") (textOutput 200)
    ]

server : ServerSpec
server = PublicAPI "Hello" `{endpoints}

%runElab declareAPI server

hello = pure ("Hello, Http! " ++ (context Request).path)
postHere = hello
greet name = pure ("Hello, " ++ name ++ "!")

%runElab exportAPI "api" server

main : IO ()
main = run $ devServer "127.0.0.1:8000" api
