module ContractTests

import Http
import Control.App.Http.Derive
import Control.App.Http.Test
import Data.Http.DeriveJSON
import Data.Http.DeriveQuery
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

commentPath : Input (Arg (String, Nat))
commentPath = path "slug" </> s "comments" </> path "id"

public export
spec : API
spec = group "notes"
    [ GET "searchNotes" (s "search" </> query Search) (textOutput 200)
    , GET "lookupNote" (nat "id") (optional (jsonOutput String 200))
    , authenticated [POST "writeNote" (jsonInput String) (jsonOutput String 201)]
    ]

%runElab deriveAPI "Notes" `{spec}

Principal : Type
Principal = String

0 NoEffects : List Error -> Type
NoEffects = Has []

namespace Server
    %runElab declareHandlers `{spec} `{Principal} `{NoEffects}

    searchNotes (Find "") = throw (badRequest (context Request).path)
    searchNotes (Find term) = pure term

    lookupNote n = pure (if n == 1 then Just "first" else Nothing)

    writeNote text = pure (context Principal ++ ": " ++ text)

    export
    runAPI : Routing e => Maybe String -> Api e
    runAPI viewer = respond (serve viewer (%runElab bindAPI `{spec}))

failing "Can't find an implementation for Context"
    leak : Has [Context Request, Exception Response] e => Handler Principal e (named ContractTests.spec "searchNotes")
    leak (Find term) = pure (context Principal ++ term)


namespace Incomplete
    failing "Missing handler: searchNotes"
        incomplete : List (Bound String Init)
        incomplete = %runElab bindAPI `{spec}

    failing "Missing handler: hello"
        %runElab exportAPI "incompleteAPI" (PublicAPI "Hello" `{Examples.HelloAPI.contract})

failing "Mismatch between"
    badClient : NotesClient -> ClientResult (Maybe String)
    badClient client = client.lookupNote True

duplicate : API
duplicate = GET "first" (s "same") (emptyAt 204) ++ GET "second" (s "same") (emptyAt 204)

failing "Duplicate route"
    %runElab deriveAPI "Duplicate" `{ContractTests.duplicate}

publicNotes : ServerSpec
publicNotes = PublicAPI "PublicNotes" `{ContractTests.spec}

failing "Protected operation in public API: writeNote"
    %runElab declareAPI publicNotes

failing "Protected operation in public API: writeNote"
    %runElab exportAPI "notesAPI" publicNotes

export
contractTests : IO ()
contractTests = do
    let client = localClient (\req => perform req (runAPI (Just "alice")))
    let notes = connectNotes client
    let greetings = connectHello (localClient (\req => perform req Examples.HelloAPI.api))
    runTests
        [ check "Hello GET" "Hello, Http! /hello" (either show id !(greetings.hello))
        , check "Hello POST" "Hello, Http! /hello/post-here" (either show id !(greetings.postHere))
        , check "Hello capture" "Hello, Ada Lovelace!" (either show id !(greetings.greet "Ada Lovelace"))
        , check "schema-only derivation keeps nullable fields required"
                (show (objectSchema [("label", schemaOf (Maybe String))] ["label"])) (show (schemaOf SchemaOnly))
        , check "inferred captures render by type" ["hello world", "comments", "42"]
                (commentPath.write ("hello world", 42)).segments
        , check "inferred captures parse by type" (Right (("hello world", 42), []))
                (commentPath.read ["hello world", "42"] (requestFromTarget Get "/" [] ""))
        , check "inferred captures reject invalid numbers" (Left "Invalid path parameter: id")
                (commentPath.read ["slug", "oops"] (requestFromTarget Get "/" [] ""))
        , do let response = (textOutput 202).encode "hello"
             check "text status and body" (202, "hello") (response.code, response.body)
        , do Right text <- notes.searchNotes (Find "A + B & café") | Left err => check "search" "success" (show err)
             check "single required query field round trip" "A + B & café" text
        , do Right r <- request client Get "/notes/search?term=" | Left err => check "empty query" "success" (show err)
             check "handler can throw a response with the request path" (400, "/notes/search") (r.code, r.body)
        , do Right r <- request client Get "/notes/search" | Left err => check "missing query" "success" (show err)
             check "missing required query field" 400 r.code
        , do Right r <- request client Get "/notes/search?term=x&term=y" | Left err => check "repeated query" "success" (show err)
             check "repeated required query field" 400 r.code
        , do Right note <- notes.lookupNote 1 | Left err => check "lookup" "success" (show err)
             check "typed response" (Just "first") note
        , do Right note <- call client (named spec "lookupNote") 2
                | Left err => check "optional" "success" (show err)
             check "declared 404 is a value" Nothing note
        , do Right text <- notes.writeNote "hello" | Left err => check "write" "success" (show err)
             check "protected handler receives scoped principal" "alice: hello" text
        , do Right r <- request client Post "/notes" | Left err => check "media" "success" (show err)
             check "contract enforces JSON content type" 415 r.code
        ]
