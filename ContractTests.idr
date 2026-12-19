module ContractTests

import Http
import Control.App.Http.Contract
import Control.App.Http.Test
import Data.Http.DeriveJSON
import Data.Http.DeriveQuery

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

Principal : Type
Principal = String

0 Needs : List Error -> Type
Needs e = Context Request e

failing "Can't find an implementation for Context"
    leak : Needs e => Handler Principal e (named ContractTests.spec "searchNotes")
    leak (Find term) = pure (context Principal ++ term)


export
contractTests : IO ()
contractTests = do
    runTests
        [ check "schema-only derivation keeps nullable fields required"
                (show (objectSchema [("label", schemaOf (Maybe String))] ["label"])) (show (schemaOf SchemaOnly))
        , check "inferred captures render by type" ["hello world", "comments", "42"]
                (commentPath.write ("hello world", 42)).segments
        , check "inferred captures parse by type" (Right (("hello world", 42), []))
                (commentPath.read ["hello world", "42"] (requestFromTarget Get "/" [] ""))
        , check "inferred captures reject invalid numbers" (Left "Invalid path parameter: id")
                (commentPath.read ["slug", "oops"] (requestFromTarget Get "/" [] ""))
        , do let response = (textOutput 202).encode "hello"
             check "text status and body" (202, "hello") (response.code, response.body)
        ]
