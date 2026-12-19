module ContractTests

import Http
import Control.App.Http.Test
import Data.Http.DeriveJSON

%language ElabReflection

public export
record SchemaOnly where
    constructor MkSchemaOnly
    label : Maybe String

%runElab deriveSchema `{SchemaOnly}

failing "Unknown default field"
    %runElab deriveJSONWith [DefaultFor "typo" `(Nothing)] `{SchemaOnly}

export
contractTests : IO ()
contractTests = do
    runTests
        [ check "schema-only derivation keeps nullable fields required"
                (show (objectSchema [("label", schemaOf (Maybe String))] ["label"])) (show (schemaOf SchemaOnly))
        ]
