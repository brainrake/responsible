module Tests.BasicAuth

import Network.HTTP
import Tests.Support

record User where
    constructor MkUser
    name : String

verify : String -> String -> App e (Maybe User)
verify "Aladdin" "open sesame" = pure (Just (MkUser "admin"))
verify "ü" "p:🔑" = pure (Just (MkUser "unicode"))
verify _ _ = pure Nothing

protected : Headers -> IO Response
protected hs = perform (requestFromTarget Get "/" hs "") $
    basicAuth "demo" verify $ pure (ok (context User).name)

-- A malformed header must not reach even a permissive verifier.
malformed : String -> IO Bool
malformed raw = do
    let req = requestFromTarget Get "/" [("Authorization", raw)] ""
    r <- perform req $ basicAuth "demo" (\_, _ => pure (Just ())) (pure (ok "accepted"))
    pure (r.code == 401)

export
basicAuthTests : IO ()
basicAuthTests = do
    let valid = "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ=="
    let auth = ("Authorization", valid)
    runTests
        [ check "Basic authorization header" (Just auth) (basicAuthorization "Aladdin" "open sesame")
        , check "Basic empty password" (Just ("Authorization", "Basic YTo=")) (basicAuthorization "a" "")
        , check "Basic rejects colon in username" Nothing (basicAuthorization "a:b" "c")
        , check "Basic rejects controls" Nothing (basicAuthorization "alice" "x\ry")
        , do r <- protected []
             check "Basic challenges missing credentials"
                (401, Just "Basic realm=\"demo\", charset=\"UTF-8\"")
                (r.code, lookupHeader "WWW-Authenticate" r.headers)
        , do r <- perform (requestFromTarget Get "/" [] "") $
                    basicAuth "a\"b\\c\r\n" verify (pure (ok "private"))
             check "Basic quotes the realm safely" (Just "Basic realm=\"a\\\"b\\\\c\", charset=\"UTF-8\"")
                (lookupHeader "WWW-Authenticate" r.headers)
        , do r <- protected [("authorization", "bAsIc  QWxhZGRpbjpvcGVuIHNlc2FtZQ==")]
             check "Basic supplies the verified principal" (200, "admin") (r.code, r.body)
        , do Just h <- pure (basicAuthorization "ü" "p:🔑") | Nothing => pure False
             r <- protected [h]
             check "Basic UTF-8 and colon in password" ("Basic w7w6cDrwn5SR", "unicode") (snd h, r.body)
        , do r <- protected [("Authorization", "Basic YWxpY2U6YmFk")]
             check "Basic rejected credentials" 401 r.code
        , do r <- protected [auth, ("authorization", valid)]
             check "Basic rejects duplicate credentials" 401 r.code
        , do rejected <- traverse malformed
                [ "Bearer YTpi", "Basic", "Basic YWxpY2U=", "Basic YTo", "Basic YTp="
                , "Basic YTo=AAAA", "Basic Oh==", "Basic YT!i", "Basic YWxpY2U6Cg==", "Basic YWxpY2U6/w=="
                ]
             check "Basic rejects malformed credentials before verification" True (all id rejected)
        ]
