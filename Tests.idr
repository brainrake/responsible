module Tests

import Http
import Control.App.Http.Test
import Language.JSON

failing "Can't find an implementation for Context"
    fabricate : Nat -> Nat
    fabricate n = context Nat

api : Has [Context Request, State Route String, Exception NoRoute] e => Api e
api = with Control.App.Http.Route.get do
    concat [ get (pure $ ok "root")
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

main : IO ()
main = do
    let req = decodeRequest "GET /posts?tag=a+b&empty=&tag=%C3%A9%26&flag HTTP/1.1\r\nHost: localhost\r\n\r\n"
    let body = decodeRequest "POST /posts HTTP/1.1\r\nX-Empty:\r\nContent-Length: 7\r\n\r\n\r\nhello"
    let json = ok (JObject [("msg", JString "hello")])
    runTests
        [ check "separate path and empty body" (Just ("/posts", "")) (map (\r => (r.path, r.body)) req)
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
        , do r <- sendRequest Get "/"
             check "root" "root" r.body
        , do r <- sendRequest Get "/posts?page=2"
             check "segment boundary and sibling fallback" "list" r.body
        , do r <- sendRequest Get "/articles/idris"
             check "capture rollback" "article:idris" r.body
        , do r <- sendRequest Get "/articles/feed"
             check "literal before capture" "feed" r.body
        , do r <- sendRequest Delete "/posts"
             check "method mismatch" (405, Just "POST, GET") (r.code, lookupHeader "Allow" r.headers)
        , do r <- sendRequest Get "/missing"
             check "unknown path" 404 r.code
        , check "JSON media type" (Just "application/json") (lookupHeader "content-type" json.headers)
        , check "UTF-8 response length" "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nContent-Type: text/plain; charset=utf-8\r\n\r\né" (encodeResponse (ok "é"))
        , check "204 has no length or body" "HTTP/1.1 204 No Content\r\n\r\n" (encodeResponse noContent)
        , do r <- perform (requestFromTarget Get "/" [] "") $ newContext "reader" $ do
                 label <- getContext String
                 pure (ok label)
             check "scoped context" "reader" r.body
        , do r <- perform (requestFromTarget Get "/context" [] "") $ newContext "reader" $
                    pure (ok (context String ++ (context Request).path))
             check "direct context access by type" "reader/context" r.body
        ]
  where
    bodyOf : Request -> String
    bodyOf r = r.body
    headersOf : Request -> Headers
    headersOf r = r.headers
