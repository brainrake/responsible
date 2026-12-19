module Examples.Hello

import Http

hello : Context Request e => Api e
hello = header ("test", "test") $
    pure (ok ("Hello, Http! " ++ (context Request).path))

greet : String -> Api e
greet name = pure (ok ("Hello, " ++ name ++ "!"))

-- Local demo only: a literal header check, not JWT verification.
admin : Context Request e => Api e
admin = case lookupHeader "Authorization" (context Request).headers of
    Nothing => pure unauthorized
    Just "Bearer demo" => pure (ok "da Truf")
    Just _ => pure forbidden

api : Has [Context Request, State Route String, Exception NoRoute] e => Api e
api = with Control.App.Http.Route.get do
    concat
        [ routes "hello"
            [ get hello
            , route "post-here" $
                post hello
            , capture String $ \name =>
                get (greet name)
            ]
        , route "admin" $ get admin
        ]

main : IO ()
main = run $ devServer "127.0.0.1:8000" api
