module Responsible.OpenAPI

import Responsible.API
import Data.List
import Data.Maybe
import Data.String

param : String -> String -> Bool -> JSON -> JSON
param location name required schema =
    JObject
        [ ("name", JString name)
        , ("in", JString location)
        , ("required", JBoolean required)
        , ("schema", schema)
        ]

parameter : Part -> Maybe JSON
parameter (PathParam name schema) = Just (param "path" name True schema)
parameter (QueryParam name required schema) = Just (param "query" name required schema)
parameter (HeaderParam name schema) = Just (param "header" name True schema)
parameter _ = Nothing

bodySchema : Part -> Maybe JSON
bodySchema (Body schema) = Just schema
bodySchema _ = Nothing

content : List (String, JSON) -> List (String, JSON)
content [] = []
content media =
    [ ("content", JObject
        [ (mime, JObject [("schema", schema)]) | (mime, schema) <- media ])
    ]

grouped : List (String, a) -> List (String, List a)
grouped entries = [(key, [v | (k, v) <- entries, k == key]) | key <- nub (map fst entries)]

response : String -> List (String, JSON) -> (String, JSON)
response code media = (code, JObject (("description", JString ("HTTP " ++ code)) :: content media))

securityName : AuthScheme -> String
securityName (Basic _) = "basicAuth"
securityName Bearer = "bearerAuth"
securityName (ApiKey name) = name

securityScheme : AuthScheme -> JSON
securityScheme (Basic _) = JObject [("type", JString "http"), ("scheme", JString "basic")]
securityScheme Bearer = JObject [("type", JString "http"), ("scheme", JString "bearer")]
securityScheme (ApiKey name) = JObject
    [ ("type", JString "apiKey")
    , ("in", JString "header")
    , ("name", JString name)
    ]

operationDoc : Endpoint -> (String, JSON)
operationDoc op =
    let parts = op.input.parts
        params = mapMaybe parameter parts
        bodies = mapMaybe bodySchema parts
        replies = grouped [(show r.status, r.media) | r <- op.output.responses]
        errors : List String = ["400" | not (null params && null bodies)] ++
                               ["401" | protected op] ++ ["415" | not (null bodies)]
        responses = [response code (catMaybes media) | (code, media) <- replies] ++
                    [response code [] | code <- errors, isNothing (lookup code replies)]
        fields =
            [ ("operationId", JString (operationName op))
            , ("parameters", JArray params)
            , ("responses", JObject responses)
            ] ++
            [ ("requestBody", JObject
                (("required", JBoolean True) :: content [("application/json", schema)]))
            | schema <- bodies
            ] ++
            [ ("security", JArray [JObject [(securityName scheme, JArray [])]])
            | scheme <- toList op.auth
            ]
    in (toLower (show op.verb), JObject fields)

||| Generate an OpenAPI 3.1 JSON document for an API.
export
openAPI : String -> String -> API -> JSON
openAPI title version api =
    let paths = grouped [(pathTemplate op, operationDoc op) | op <- api]
        schemes = nub (mapMaybe auth api)
    in JObject $
        [ ("openapi", JString "3.1.0")
        , ("info", JObject
            [ ("title", JString title)
            , ("version", JString version)
            ])
        , ("paths", JObject [(path, JObject methods) | (path, methods) <- paths])
        ] ++
        [ ("components", JObject
            [ ("securitySchemes", JObject [(securityName s, securityScheme s) | s <- schemes]) ])
        | not (null schemes)
        ]
