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

getHello, postHere : Context Request e => App e String
getHello = pure ("Hello, Http! " ++ (context Request).path)
postHere = getHello

getHelloByName : String -> App e String
getHelloByName name = pure ("Hello, " ++ name ++ "!")

export
api : Routing e => Application e
api = %runElab bindAPI `{endpoints}

main : IO ()
main = devServer "Hello" endpoints api
