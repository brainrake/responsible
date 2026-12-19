module Data.Http.Schema

import public Data.Http.Codec

public export
interface HasSchema a where
    constructor MkSchema
    schema : JSON

public export
schemaOf : (a : Type) -> HasSchema a => JSON
schemaOf a = schema {a}

public export
HasSchema String where
    schema = JObject [("type", JString "string")]

public export
HasSchema Bool where
    schema = JObject [("type", JString "boolean")]

public export
HasSchema Double where
    schema = JObject [("type", JString "number")]

public export
HasSchema Integer where
    schema = JObject
        [ ("type", JString "integer")
        , ("minimum", JNumber (-9007199254740991.0))
        , ("maximum", JNumber 9007199254740991.0)
        ]

public export
HasSchema Int where
    schema = schemaOf Integer

public export
HasSchema Nat where
    schema = JObject
        [ ("type", JString "integer")
        , ("minimum", JNumber 0)
        , ("maximum", JNumber 9007199254740991.0)
        ]

public export
HasSchema JSON where
    schema = JObject []

public export
HasSchema a => HasSchema (List a) where
    schema = JObject
        [ ("type", JString "array")
        , ("items", schema {a})
        ]

public export
HasSchema a => HasSchema (Maybe a) where
    schema = JObject
        [ ("anyOf", JArray
            [ schema {a}
            , JObject [("type", JString "null")]
            ])
        ]

public export
objectSchema : List (String, JSON) -> List String -> JSON
objectSchema fields required = JObject
    [ ("type", JString "object")
    , ("properties", JObject fields)
    , ("required", JArray (map JString required))
    ]

public export
envelopeSchema : String -> JSON -> JSON
envelopeSchema key inner = objectSchema [(key, inner)] [key]
