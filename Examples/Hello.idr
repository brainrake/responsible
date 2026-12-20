module Examples.Hello

import Network.HTTP

hello : Context Request e => Application e
hello = pure (ok ("Hello, Http! " ++ (context Request).path))

greet : String -> Application e
greet name = pure (ok ("Hello, " ++ name ++ "!"))

||| Hello routes shared by the native and Node servers.
export
api : Routing e => Application e
api = with Network.HTTP.Route.get do
    routes "hello"
        [ get hello
        , route "post-here" $ post hello
        , capture String $ \name => get (greet name)
        ]

main : IO ()
main = run $ devServer "127.0.0.1:8000" api
