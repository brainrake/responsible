module Examples.Basic

import Network.HTTP

export
basic : Routing e => Application e
basic = with Network.HTTP.Route.get do
    routes "hello"
        [ get $ pure (ok "Hello, Http!")
        , capture String $ \name => get $ pure (ok ("Hello, " ++ name ++ "!"))
        ]

main : IO ()
main = run $ listen "127.0.0.1:8000" basic
