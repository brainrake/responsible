module Examples.Basic

import Http

export
basic : Routing e => Api e
basic = with Control.App.Http.Route.get do
    routes "hello"
        [ get $ pure (ok "Hello, Http!")
        , capture String $ \name => get $ pure (ok ("Hello, " ++ name ++ "!"))
        ]

main : IO ()
main = run $ devServer "127.0.0.1:8000" basic
