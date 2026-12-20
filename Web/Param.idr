module Web.Param

import Data.JSON
import Data.String

||| Parse text from a path, query parameter or header.
public export
interface FromParam a where
    ||| Return `Nothing` when the text does not represent a valid value.
    fromParam : String -> Maybe a

export
FromParam String where
    fromParam = Just

export
FromParam Nat where
    fromParam s = if all isDigit (unpack s) then parsePositive s else Nothing

export
FromParam Integer where
    fromParam s = if trim s == s then parseInteger s else Nothing

export
FromParam Int where
    fromParam s = do
        n <- the (Maybe Integer) (fromParam s)
        let i = the Int (cast n)
        if cast i == n then Just i else Nothing

export
FromParam Bool where
    fromParam "true" = Just True
    fromParam "false" = Just False
    fromParam _ = Nothing

||| Render a path, query or header value and describe its schema.
public export
interface ToParam a where
    ||| Render a value before URL encoding.
    toParam : a -> String
    ||| Describe the parameter type for OpenAPI.
    paramSchema : JSON
    ||| Encode a parameter default as a JSON value.
    paramValue : a -> JSON
    paramValue = JString . toParam

public export
ToParam String where
    toParam = id
    paramSchema = JObject [("type", JString "string")]

public export
ToParam Nat where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject
        [ ("type", JString "integer")
        , ("minimum", JNumber 0)
        ]

public export
ToParam Int where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject [("type", JString "integer")]

public export
ToParam Integer where
    toParam = show
    paramValue = toJSON
    paramSchema = JObject [("type", JString "integer")]

public export
ToParam Bool where
    toParam True = "true"
    toParam False = "false"
    paramValue = JBoolean
    paramSchema = JObject [("type", JString "boolean")]
