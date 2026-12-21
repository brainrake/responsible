module Tests.API

import Responsible
import Responsible.API.Literals
import Responsible.CLI
import Tests.Support
import System
import Examples.HelloAPI

%language ElabReflection

public export
record SchemaOnly where
    constructor MkSchemaOnly
    label : Maybe String

%runElab deriveSchema `{SchemaOnly}

failing "Unknown default field"
    %runElab deriveJSONWith [DefaultFor "typo" `(Nothing)] `{SchemaOnly}

public export
record Search where
    constructor Find
    term : String

%runElab deriveQuery `{Search}

failing "Unknown default field"
    %runElab deriveQueryWith [("typo", `(42))] `{Search}

failing "Optional query field cannot have a default"
    %runElab deriveQueryWith [("label", `("test"))] `{SchemaOnly}

commentPath : Input [String, Nat]
commentPath = path "slug" </> "comments" </> path "id"

replies : API
replies = commentPath </> nat "reply" </> GET text

public export
data Note = MkNote Nat

public export
spec : API
spec = "notes" </>
    [ "search" </> query Search </> GET text
    , "viewer" </> GET (json (Maybe String))
    , "history" </> str "owner" </> nat "id" </> str "rev" </> GET text
    , nat "id" </> GET (optional (json String))
    , authenticated (Basic "notes") $ POST {name = "writeNote", status = 202} String (json String)
    ]

%runElab deriveClient "Hello" `{Examples.HelloAPI.endpoints}
%runElab deriveClient "Notes" `{spec}

Principal : Type
Principal = String

audit : API
audit = "audit-log" </> nat "id" </> "status" </> GET {name = "auditStatus"} text

auditStatus : Nat -> App e String
auditStatus = pure . show

failing "Unknown resource loader: loadAuditLogById"
    auditAPI : Routing e => Application e
    auditAPI = %runElab bindAPI `{audit} {loaders = [`{loadAuditLogById}]}

failing "Expected loadAuditLogById : key -> App e row"
    loadAuditLogById : Nat -> Nat
    loadAuditLogById = S

    auditAPI : Routing e => Application e
    auditAPI = %runElab bindAPI `{audit} {loaders = [`{loadAuditLogById}]}

namespace WrongKey
    loadAuditLogById : String -> App e Note
    loadAuditLogById = pure . MkNote . length

    auditStatus : Context Note e => App e String
    auditStatus = pure "ok"

    failing "Mismatch between"
        auditAPI : Routing e => Application e
        auditAPI = %runElab bindAPI `{audit} {loaders = [`{loadAuditLogById}]}

namespace Other
    export
    loadAuditLogById : Nat -> App e Note
    loadAuditLogById = pure . MkNote

failing "Ambiguous resource loader: loadAuditLogById"
    auditAPI : Routing e => Application e
    auditAPI = %runElab bindAPI `{audit} {loaders = [`{loadAuditLogById}]}

failing "Duplicate resource loader: loadAuditLogById"
    auditAPI : Routing e => Application e
    auditAPI = %runElab bindAPI `{audit} {loaders = [`{Other.loadAuditLogById}, `{WrongKey.loadAuditLogById}]}

failing "Unused resource loader: Other.loadAuditLogById"
    unused : Routing e => Application e
    unused = %runElab bindAPI `{Examples.HelloAPI.endpoints} {loaders = [`{Other.loadAuditLogById}]}

rawAudit : Routing e => Application e
rawAudit = %runElab bindAPI `{audit}

namespace Resolved
    auditStatus : Context Note e => App e String
    auditStatus = let MkNote n = context Note in pure ("note " ++ show n)

    export
    resolvedAudit : Routing e => Application e
    resolvedAudit = %runElab bindAPI `{audit} {loaders = [`{Other.loadAuditLogById}]}

verify : Exception Response e => String -> String -> App e (Maybe Principal)
verify "alice" "p:ass" = pure (Just "alice")
verify "error" _ = throw serverError
verify _ _ = pure Nothing

namespace Server
    loadHistoryByOwnerById : Nat -> App e Note
    loadHistoryByOwnerById = pure . MkNote

    getSearch : Has [Context Request, Exception Response] e => Search -> App e String
    getSearch (Find "") = throw (badRequest (context Request).path)
    getSearch (Find term) = pure term

    getViewer : Context (Maybe Principal) e => App e (Maybe Principal)
    getViewer = pure (context (Maybe Principal))

    getHistoryByOwnerByIdByRev : Context Note e => String -> String -> App e String
    getHistoryByOwnerByIdByRev owner rev = do
        let MkNote n = context Note
        pure (owner ++ ":" ++ show n ++ ":" ++ rev)

    getNotesById : Nat -> App e (Maybe String)
    getNotesById n = pure (if n == 1 then Just "first" else Nothing)

    writeNote : Has [Context Principal, Context (Maybe Principal), Exception Response] e => String -> App e String
    writeNote text = do
        let user = context Principal
        unless (context (Maybe Principal) == Just user) $ throw serverError
        pure (user ++ ": " ++ text)

    export
    runAPI : Routing e => Application e
    runAPI = %runElab bindAPI `{spec}
        { auth = Just `{verify}
        , loaders = [`{loadHistoryByOwnerById}]
        }

public export
tokenAPI : API
tokenAPI = authenticated Bearer $ "me" </> GET text

%runElab deriveClient "Token" `{tokenAPI}

namespace Tokens
    getMe : Context Principal e => App e String
    getMe = pure (context Principal)

    verifyToken : String -> App e (Maybe Principal)
    verifyToken key = pure (if key == "demo" then Just "alice" else Nothing)

    export
    dispatchToken : Routing e => Application e
    dispatchToken = %runElab bindAPI `{tokenAPI} {auth = Just `{verifyToken}}

    failing "Mismatch between"
        wrongVerifier : Routing e => Application e
        wrongVerifier = %runElab bindAPI `{tokenAPI} {auth = Just `{verify}}

mixed : API
mixed = spec ++ tokenAPI

failing "Expected one authentication scheme per API"
    %runElab deriveClient "Mixed" `{Tests.API.mixed}

failing "Can't find an implementation for Context"
    leak : Has [Context Request, Exception Response] e => Handler Principal e (named Tests.API.spec "getSearch")
    leak (Find term) = pure (context Principal ++ term)

cliSpec : API
cliSpec = imap {ys = [(String, Nat)]} (\[s, n] => [(s, n)]) (\[(s, n)] => [s, n]) commentPath </>
          header String "X-Reader" </> queryParam Nat "page" </> queryOpt String "tag" </>
          POST {name = "reply"} String text

sample : API
sample = "sample" </> nat "id" </> GET text

namespace WrongArgument
    getSampleById : String -> App e String
    getSampleById = pure

    failing "Mismatch between"
        badArgument : Routing e => Application e
        badArgument = %runElab bindAPI `{sample}

namespace WrongResult
    getSampleById : Nat -> App e Nat
    getSampleById = pure

    failing "Mismatch between"
        badResult : Routing e => Application e
        badResult = %runElab bindAPI `{sample}

namespace MissingContext
    getSampleById : Context Principal e => Nat -> App e String
    getSampleById _ = pure (context Principal)

    failing "Can't find an implementation for Context"
        badContext : Routing e => Application e
        badContext = %runElab bindAPI `{sample}

namespace Incomplete
    failing "Missing handler: getSearch"
        getSearch : Search -> App e String
        incompleteAPI : Routing e => Application e
        incompleteAPI = %runElab bindAPI `{spec} {auth = Just `{verify}}

    failing "Missing handler: getHello"
        incompleteAPI : Routing e => Application e
        incompleteAPI = %runElab bindAPI `{Examples.HelloAPI.endpoints}

failing "Unknown operation: missing"
    missing : Endpoint
    missing = named Tests.API.spec "missing"

failing "Mismatch between"
    badClient : NotesClient -> Result (Maybe String)
    badClient client = client.getNotesById True

duplicate : API
duplicate = routes ["same" </> GET noContent, "same" </> GET noContent]

failing "Duplicate route: GET /same"
    %runElab deriveClient "Duplicate" `{Tests.API.duplicate}

collision : API
collision = "api" </>
    [ "users" </> str "user" </> "recent-posts" </> GET text
    , "tags" </> str "tag" </> "recent_posts" </> GET text
    ]

failing "Duplicate operation: getRecentPosts"
    %runElab deriveClient "Collision" `{Tests.API.collision}

failing "Unused authentication verifier: verify"
    unusedAuth : Routing e => Application e
    unusedAuth = %runElab bindAPI `{audit} {auth = Just `{verify}}

failing "Missing authentication verifier for writeNote"
    notesAPI : Routing e => Application e
    notesAPI = %runElab bindAPI `{Tests.API.spec}

doc : JSON -> List String -> Maybe JSON
doc json [] = Just json
doc json (key :: rest) = either (const Nothing) (\child => doc child rest) (field key json)

export
apiTests : IO ()
apiTests = do
    let anonymous = local (\req => perform req runAPI)
    let Just notes = connectNotesAs "alice" "p:ass" anonymous | Nothing => exitFailure
    let Just auth = basicAuthorization "alice" "p:ass" | Nothing => exitFailure
    let client = withHeader auth anonymous
    let guest = connectNotes anonymous
    let tokens = local (\req => perform req dispatchToken)
    let schema = openAPI "Notes" "1" spec
    let bearer = openAPI "Token" "1" tokenAPI
    let greetings = connectHello (local (\req => perform req Examples.HelloAPI.api))
    let parseReply = parseArgs (named cliSpec "reply")
    runTests
        [ check "route blocks preserve order" (the (List String) ["getHello", "postHere", "getHelloByName"])
                (map operationName Examples.HelloAPI.endpoints)
        , check "Hello GET" "Hello, Http! /hello" (either show id !(greetings.getHello))
        , check "Hello POST" "Hello, Http! /hello/post-here" (either show id !(greetings.postHere))
        , check "Hello capture" "Hello, Ada Lovelace!" (either show id !(greetings.getHelloByName "Ada Lovelace"))
        , check "schema-only derivation keeps nullable fields required"
                (show (objectSchema [("label", schemaOf (Maybe String))] ["label"])) (show (schemaOf SchemaOnly))
        , check "literal URL takes no arguments" "/notes/viewer" (url (named spec "getViewer"))
        , check "grouped captures stay flat" "/hello/comments/42/7"
                (url (named replies "getCommentsByIdByReply") "hello" 42 7)
        , do let parts = (header String "X-Reader" </> queryParam Nat "page").write ["alice", 2]
             check "header and query inputs" ([("X-Reader", "alice")], "/?page=2") (parts.headers, renderURL parts)
        , check "CLI usage follows argument order" "reply <slug> <id> <JSON|-> X-Reader=... page=... [tag=...]"
                (usage (named cliSpec "reply"))
        , check "CLI decodes grouped captures, JSON, headers and query" (Right ([("a+b", 2), "bob", 3, Just "x=y", "hi"]))
                (parseReply ["a+b", "2", "\"hi\"", "tag=x=y", "page=3", "x-reader=bob"])
        , check "CLI rejects undeclared options" (Left "Unknown argument: typo")
                (parseReply ["a", "2", "\"hi\"", "typo=3"])
        , check "CLI rejects repeated headers" (Left "Repeated header: X-Reader")
                (parseReply ["a", "2", "\"hi\"", "page=3", "X-Reader=bob", "x-reader=ann"])
        , check "inferred captures render by type" ["hello world", "comments", "42"]
                (commentPath.write ["hello world", 42]).segments
        , check "inferred captures parse by type" (Right (["hello world", 42], []))
                (commentPath.read ["hello world", "42"] (requestFromTarget Get "/" [] ""))
        , check "inferred captures reject invalid numbers" (Left "Invalid path parameter: id")
                (commentPath.read ["slug", "oops"] (requestFromTarget Get "/" [] ""))
        , check "default response codes" [200, 201, 200, 200, 200, 204]
                [r.status | ops <- [GET text, POST String text, POST () text, PUT String text, DELETE text, DELETE noContent],
                            op <- ops, r <- op.output.responses]
        , check "override keeps optional 404" [404, 206]
                [r.status | op <- GET {status = 206} (optional text), r <- op.output.responses]
        , do Right text <- notes.getSearch (Find "A + B & café") | Left err => check "search" "success" (show err)
             check "single required query field round trip" "A + B & café" text
        , do Right r <- request client Get "/notes/search?term=" | Left err => check "empty query" "success" (show err)
             check "handler can throw a response with the request path" (400, "/notes/search") (r.code, r.body)
        , do Right r <- request client Get "/notes/search" | Left err => check "missing query" "success" (show err)
             check "missing required query field" 400 r.code
        , do Right r <- request client Get "/notes/search?term=x&term=y" | Left err => check "repeated query" "success" (show err)
             check "repeated required query field" 400 r.code
        , do let req = requestFromTarget Get "/audit-log/42/status" [] ""
             check "only registered loaders consume captures" ("42", "note 42")
                   ((!(perform req rawAudit)).body, (!(perform req resolvedAudit)).body)
        , check "loader consumes only its key" "alice:42:latest"
                (either show id !(notes.getHistoryByOwnerByIdByRev "alice" 42 "latest"))
        , do Right note <- notes.getNotesById 1 | Left err => check "lookup" "success" (show err)
             check "typed response" (Just "first") note
        , do Right r <- raw client (named spec "getNotesById") 2 | Left err => check "raw" "success" (show err)
             check "raw response retains the declared status" 404 r.code
        , do Right note <- call client (named spec "getNotesById") 2
                | Left err => check "optional" "success" (show err)
             check "declared 404 is a value" Nothing note
        , do Right user <- notes.getViewer | Left err => check "viewer" "success" (show err)
             check "public handler sees signed-in principal" (Just "alice") user
        , do Right user <- guest.getViewer | Left err => check "guest" "success" (show err)
             check "public handler sees anonymous request" Nothing user
        , do let Just h = basicAuthorization "error" "test" | Nothing => pure False
             let send = \verb, path => perform (requestFromTarget verb path [h] "") runAPI
             miss <- send Get "/missing"
             wrongMethod <- send Get "/notes"
             matched <- send Post "/notes"
             check "only matched routes run the verifier and catch its response" (404, 405, 500)
                   (miss.code, wrongMethod.code, matched.code)
        , do Right r <- request anonymous Post "/notes" | Left err => check "challenge" "success" (show err)
             check "Basic challenge precedes input decoding" (401, Just "Basic realm=\"notes\", charset=\"UTF-8\"")
                (r.code, lookupHeader "WWW-Authenticate" r.headers)
        , do let Just denied = connectNotesAs "alice" "wrong" anonymous | Nothing => pure False
             Left (UnexpectedStatus r) <- denied.writeNote "hello" | _ => pure False
             check "Basic verifier rejects wrong password" 401 r.code
        , check "Basic rejects invalid client credentials" True (isNothing (connectNotesAs "a:b" "pass" anonymous))
        , check "Basic OpenAPI scheme" (Just (JObject [("type", JString "http"), ("scheme", JString "basic")]))
                (doc schema ["components", "securitySchemes", "basicAuth"])
        , check "Basic OpenAPI requirement" (Just (JArray [JObject [("basicAuth", JArray [])]]))
                (doc schema ["paths", "/notes", "post", "security"])
        , check "OpenAPI leaves public routes anonymous" Nothing
                (doc schema ["paths", "/notes/viewer", "get", "security"])
        , check "Bearer OpenAPI scheme" (Just (JString "bearer"))
                (doc bearer ["components", "securitySchemes", "bearerAuth", "scheme"])
        , check "Bearer rejects malformed tokens" True (isNothing (connectTokenAs "bad token" tokens))
        , check "API key uses the declared header" (Just ("X-Key", "demo")) (authHeader (ApiKey "X-Key") "demo")
        , do let Just token = connectTokenAs "demo" tokens | Nothing => pure False
             check "Bearer strips the scheme before verification" "alice" (either show id !(token.getMe))
        , do let Just denied = connectTokenAs "unknown" tokens | Nothing => pure False
             Left (UnexpectedStatus r) <- denied.getMe | _ => pure False
             check "Bearer requires a verified token" 401 r.code
        , do Left (UnexpectedStatus r) <- (connectToken tokens).getMe | _ => pure False
             check "Bearer challenge" (401, Just "Bearer") (r.code, lookupHeader "WWW-Authenticate" r.headers)
        , do Right r <- raw client (named spec "writeNote") "hello" | Left err => check "status" "success" (show err)
             check "server uses the POST override" 202 r.code
        , do Right text <- notes.writeNote "hello" | Left err => check "write" "success" (show err)
             check "protected handler receives scoped principal" "alice: hello" text
        , do Right r <- request client Post "/notes" | Left err => check "media" "success" (show err)
             check "API enforces JSON content type" 415 r.code
        ]
