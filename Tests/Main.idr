module Tests.Main

import Network.HTTP
import Data.IORef
import Data.String
import Language.JSON
import Tests.API
import Tests.BasicAuth
import Tests.Support
import Examples.Basic
import Examples.Pokepeare

failing "Can't find an implementation for IsJust"
    badAddress : NetworkAddress
    badAddress = "256.0.0.1:80"

failing "Can't find an implementation for Context"
    fabricate : Nat -> Nat
    fabricate n = context Nat

failing "Can't find an implementation for PrimIO"
    bypassLogger : Log e => App e ()
    bypassLogger = primIO (putStrLn "unscoped")

failing "Can't find an implementation for HasErr"
    unhandled : ServerApp
    unhandled = around (pure ()) pure (throw "unhandled")

checkAround : IO Bool
checkAround = do
    serial <- synchronized
    events <- newIORef ""
    let mark = \s => modifyIORef events (++ s)
    let wrap : String -> ServerApp -> ServerApp
        wrap name = around (mark name $> toLower name) mark
    r <- perform (requestFromTarget Get "/" [] "") $
        serial (wrap "A" (method Post (pure noContent))) <+>
        middlewares [serial, wrap "B", wrap "C"] (respond (throw forbidden))
    check "cleanup runs before fallback and inside out on a response" (403, "AaBCcb") (r.code, !(readIORef events))

logged : Log e => Application e
logged = respond action
  where
    action : Log es => Application es
    action = do
        logStr "status"
        log 200
        pure (ok "ok")

api : Routing e => Application e
api = with Network.HTTP.Route.get do
    concat [ get (pure $ ok "root")
           , route "numbers" $ post $ jsonBody (List Nat) $ \ns => pure (ok (toJSON ns))
           , route "echo" $ capture String $ \s => get (pure (ok s))
           , route "flag" $ get $ query "on" $ \b => pure (ok (show (the Bool b)))
           , route "text" $ post $ requireHeader "X-Count" $ \n => textBody $ \s =>
                pure (ok (show (the Nat n) ++ s))
           , route "post" (pure $ ok "singular")
           , route "posts" $ post (pure $ created "new")
           , route "posts" $ get (pure $ ok "list")
           , routes "articles"
                [ route "feed" $ get (pure $ ok "feed")
                , param $ \slug => route "comments" $ get (pure $ ok "comments")
                , param $ \slug => get (pure $ ok $ "article:" ++ slug)
                ]
           ]

sendRequest : Method -> String -> IO Response
sendRequest m target = perform (requestFromTarget m target [] "") api

pokemon : String -> IO Response
pokemon name = perform (requestFromTarget Get ("/pokemon/" ++ name) [] "") $
    pokepeare (local dex) (local translator)
  where
    dex : Request -> IO Response
    dex req = pure $ case req.path of
        "/pokemon/bulbasaur/" => ok #"{"species":{"name":"bulbasaur"}}"#
        "/pokemon-species/bulbasaur/" => ok #"{"flavor_text_entries":[{"language":{"name":"fr"}},{"language":{"name":"en"},"flavor_text":"A strange\nseed"}]}"#
        "/pokemon/broken/" => ok "{}"
        _ => notFound
    translator : Request -> IO Response
    translator req = pure $ case (req.method, req.path, decodeJSON {a=JSON} req.body) of
        (Post, "/translate/shakespeare.json", Right (JObject [("text", JString "A strange seed")])) =>
            ok #"{"contents":{"translated":"A strange seed wast planted"}}"#
        _ => badGateway

main : IO ()
main = do
    let req = decodeRequest "GET /posts?tag=a+b&empty=&tag=%C3%A9%26&flag HTTP/1.1\r\nHost: localhost\r\n\r\n"
    let body = decodeRequest "POST /posts HTTP/1.1\r\nX-Empty:\r\nContent-Length: 7\r\n\r\n\r\nhello"
    let json = ok (JObject [("msg", JString "hello")])
    let numbers = \s => perform (requestFromTarget Post "/numbers" [("content-type", "Application/JSON; charset=utf-8")] s) api
    let client = local (\req => perform req api)
    let (addr, port) = the NetworkAddress "192.0.2.255:65535"
    runTests
        [ checkAround
        , check "checked IPv4 literal" ("192.0.2.255", 65535) (show addr, port)
        , check "runtime IPv4 address" (Just ("0.0.0.0", 1))
                (map (\(a, p) => (show a, p)) (networkAddressFromString "0.0.0.0:1"))
        , check "reject malformed addresses and ports" True $
              all (isNothing . networkAddressFromString)
                  [ "1.2.3:80", "1.2.3.4.5:80", "1.2..4:80", "1.2.256.4:80", "01.2.3.4:80"
                  , "1.2.3.4", "1.2.3.4:", "1.2.3.4:0", "1.2.3.4:65536", "1.2.3.4:80x"
                  ]
        , do r <- perform (requestFromTarget Get "/hello/Ada%20Lovelace" [] "") basic
             check "Basic greeting" "Hello, Ada Lovelace!" r.body
        , do r <- pokemon "bulbasaur"
             check "Pokepeare translates English text" (200, #"{"name":"bulbasaur","description":"A strange seed wast planted"}"#) (r.code, r.body)
        , check "Pokepeare missing Pokémon" 404 (!(pokemon "missing")).code
        , check "Pokepeare malformed upstream data" 502 (!(pokemon "broken")).code
        , check "separate path and empty body" (Just ("/posts", "")) (map (\r => (r.path, r.body)) req)
        , check "group and decode query values"
            (Just
                [ ("tag", ["a b", "é&"])
                , ("empty", [""])
                , ("flag", [""])
                ])
            (map query req)
        , check "preserve body CRLF after empty header" (Just "\r\nhello") (map bodyOf body)
        , check "headerless request" (Just "") (map bodyOf (decodeRequest "GET / HTTP/1.0\r\n\r\n"))
        , check "case-insensitive header lookup" (Just "") (body >>= lookupHeader "x-empty" . headersOf)
        , check "replace header regardless of case" [("Foo", "new")] (setHeader ("Foo", "new") [("foo", "old")])
        , do r <- sendRequest Get "/posts?page=2"
             check "segment boundary and sibling fallback" "list" r.body
        , do r <- sendRequest Get "/articles/idris"
             check "capture rollback" "article:idris" r.body
        , do r <- sendRequest Get "/articles//comments"
             check "empty capture does not match" 404 r.code
        , do r <- sendRequest Get "/articles/café/comments"
             check "nested literal after a Unicode capture" "comments" r.body
        , do r <- sendRequest Get "/articles/feed"
             check "literal before capture" "feed" r.body
        , do r <- sendRequest Delete "/posts"
             check "method mismatch" (405, Just "POST, GET") (r.code, lookupHeader "Allow" r.headers)
        , check "earlier response headers win" [("X", "first")]
                (setResponseHeaders [("X", "first"), ("x", "last")] noContent).headers
        , check "JSON media type" (Just "application/json") (lookupHeader "content-type" json.headers)
        , check "UTF-8 response length" "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nContent-Type: text/plain; charset=utf-8\r\n\r\né" (encodeResponse (ok "é"))
        , check "204 has no length or body" "HTTP/1.1 204 No Content\r\n\r\n" (encodeResponse noContent)
        , do r <- numbers "[1,-2]"
             check "invalid array element" 400 r.code
        , do r <- numbers "[1.2]"
             check "reject fractional natural" 400 r.code
        , do r <- numbers "["
             check "reject malformed JSON" 400 r.code
        , do r <- sendRequest Post "/numbers"
             check "missing JSON media type" 415 r.code
        , do r <- sendRequest Get "/echo/a+b%2Fc"
             check "decode capture after splitting" "a+b/c" r.body
        , do r <- sendRequest Get "/flag?on=true"
             check "typed query" "True" r.body
        , do r <- sendRequest Get "/flag?on=false&on=true"
             check "reject repeated scalar query" 400 r.code
        , do r <- sendRequest Get "/flag"
             check "missing required query" 400 r.code
        , do r <- perform (requestFromTarget Post "/text" [("x-count", "2")] "hi") api
             check "typed header and text body" "2hi" r.body
        , check "client query encoding" "/search?tag=a%2Bb%20%26%20%C3%A9&tag=%2F"
                (withQuery "/search"
                    [ ("tag", "a+b & é")
                    , ("tag", "/")
                    ])
        , do result <- sendJSON client Post "/numbers" (the (List Nat) [1,2])
             check "client JSON round trip" (Just (the (List Nat) [1,2])) (either (const Nothing) Just (result >>= expectJSON))
        , do result <- the (Result String) (getJSON client "/missing")
             check "client preserves HTTP failures" (the Int 404) (case result of Left (UnexpectedStatus r) => r.code; _ => 0)
        , do result <- the (Result String) (getJSON client "/")
             check "client reports invalid JSON" True (case result of Left (InvalidJSON _) => True; _ => False)
        , do result <- request (withHeader ("Content-Length", "1") client) Get "/"
             check "transport owns Content-Length" True (case result of Left (InvalidRequest _) => True; _ => False)
        , do r <- perform (requestFromTarget Get "/context" [] "") $ newContext "reader" $ do
                 label <- getContext String
                 pure (ok (label ++ (context Request).path))
             check "scoped context by type" "reader/context" r.body
        , do messages <- newIORef []
             r <- perform (requestFromTarget Get "/" [] "") $
                    withLogger (\msg => modifyIORef messages (++ [msg])) logged
             check "scoped logger survives an error layer" (200, ["status", "200"]) (r.code, !(readIORef messages))
        ]
    basicAuthTests
    apiTests
  where
    bodyOf : Request -> String
    bodyOf r = r.body
    headersOf : Request -> Headers
    headersOf r = r.headers
