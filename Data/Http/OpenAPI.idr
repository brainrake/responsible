module Data.Http.OpenAPI

import Data.Http.Contract
import Data.Http.Method
import Data.List
import Data.Maybe
import Data.String
import Language.JSON

segment : Part -> Maybe String
segment (Literal s) = Just s
segment (PathParam name _) = Just ("{" ++ name ++ "}")
segment _ = Nothing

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

operationDoc : Endpoint -> (String, JSON)
operationDoc op =
    let parts = op.input.parts
        params = mapMaybe parameter parts
        bodies = mapMaybe bodySchema parts
        replies = grouped [(show r.status, r.media) | r <- op.output.responses]
        errors : List String = ["400" | not (null params && null bodies)] ++
                               ["401" | op.protected] ++ ["415" | not (null bodies)]
        responses = [response code (catMaybes media) | (code, media) <- replies] ++
                    [response code [] | code <- errors, isNothing (lookup code replies)]
        fields =
            [ ("operationId", JString op.name)
            , ("parameters", JArray params)
            , ("responses", JObject responses)
            ] ++
            [ ("requestBody", JObject
                (("required", JBoolean True) :: content [("application/json", schema)]))
            | schema <- bodies
            ] ++
            [ ("security", JArray [JObject [("Authorization", JArray [])]])
            | op.protected
            ]
    in (toLower (show op.verb), JObject fields)

||| Generate an OpenAPI 3.1 JSON document from a title, version and contract.
export
openAPI : String -> String -> API -> JSON
openAPI title version api =
    let paths = grouped
            [ ("/" ++ joinBy "/" (mapMaybe segment op.input.parts), operationDoc op)
            | op <- api
            ]
        auth = JObject
            [ ("type", JString "apiKey")
            , ("in", JString "header")
            , ("name", JString "Authorization")
            ]
    in JObject $
        [ ("openapi", JString "3.1.0")
        , ("info", JObject
            [ ("title", JString title)
            , ("version", JString version)
            ])
        , ("paths", JObject [(path, JObject methods) | (path, methods) <- paths])
        ] ++
        [ ("components", JObject
            [ ("securitySchemes", JObject [("Authorization", auth)]) ])
        | any protected api
        ]
