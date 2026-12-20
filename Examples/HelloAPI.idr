module Examples.HelloAPI

import Responsible
import public Responsible.API.Do
import Responsible.API.Literals

%language ElabReflection

public export
endpoints : API
endpoints = "hello" </> do
    GET text
    "post-here" </> POST {name = "postHere"} () text
    str "name" </> GET text

server : ServerSpec
server = Public "Hello" `{endpoints}

%runElab declareAPI server

getHello = pure ("Hello, Http! " ++ (context Request).path)
postHere = getHello
getHelloByName name = pure ("Hello, " ++ name ++ "!")

%runElab exportAPI "api" server

main : IO ()
main = devServer "Hello" endpoints api
