module Data.Http.Codec

import Data.List
import Data.String
import public Language.JSON

public export
interface FromParam a where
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

public export
data DecodeError = Invalid String | At String DecodeError

export
Show DecodeError where
    show (Invalid reason) = reason
    show (At key err) = key ++ ": " ++ show err

public export
interface FromJSON a where
    constructor MkFromJSON
    fromJSON : JSON -> Either DecodeError a

public export
interface ToJSON a where
    constructor MkToJSON
    toJSON : a -> JSON

export
decodeJSON : FromJSON a => String -> Either DecodeError a
decodeJSON input = case Language.JSON.parse input of
    Nothing => Left (Invalid "Malformed JSON")
    Just value => fromJSON value

export
FromJSON JSON where
    fromJSON = Right

export
ToJSON JSON where
    toJSON = id

export
FromJSON String where
    fromJSON (JString s) = Right s
    fromJSON _ = Left (Invalid "Expected string")

export
ToJSON String where
    toJSON = JString

export
FromJSON Bool where
    fromJSON (JBoolean b) = Right b
    fromJSON _ = Left (Invalid "Expected boolean")

export
ToJSON Bool where
    toJSON = JBoolean

export
FromJSON Double where
    fromJSON (JNumber n) = Right n
    fromJSON _ = Left (Invalid "Expected number")

export
ToJSON Double where
    toJSON = JNumber

-- Language.JSON represents numbers as Double. Reject fractional and unsafe IDs.
export
FromJSON Integer where
    fromJSON (JNumber n) =
        if abs n <= 9007199254740991.0 && floor n == n
            then Right (cast n)
            else Left (Invalid "Expected safe integer")
    fromJSON _ = Left (Invalid "Expected integer")

export
ToJSON Integer where
    toJSON n = JNumber (cast n)

export
FromJSON Nat where
    fromJSON value = do
        n <- the (Either DecodeError Integer) (fromJSON value)
        if n < 0 then Left (Invalid "Expected nonnegative integer") else Right (cast n)

export
ToJSON Nat where
    toJSON n = toJSON (the Integer (cast n))

export
FromJSON Int where
    fromJSON value = do
        n <- the (Either DecodeError Integer) (fromJSON value)
        let i = the Int (cast n)
        if cast i == n then Right i else Left (Invalid "Integer out of range")

export
ToJSON Int where
    toJSON n = toJSON (the Integer (cast n))

export
FromJSON a => FromJSON (Maybe a) where
    fromJSON JNull = Right Nothing
    fromJSON value = Just <$> fromJSON value

export
ToJSON a => ToJSON (Maybe a) where
    toJSON = maybe JNull toJSON

atKey : FromJSON a => String -> JSON -> Either DecodeError a
atKey key value = case fromJSON value of
    Left err => Left (At key err)
    Right x => Right x

export
FromJSON a => FromJSON (List a) where
    fromJSON (JArray xs) = traverse (\(i, x) => atKey (show i) x) (zip [0..length xs] xs)
    fromJSON _ = Left (Invalid "Expected array")

export
ToJSON a => ToJSON (List a) where
    toJSON xs = JArray (map toJSON xs)

export
field : FromJSON a => String -> JSON -> Either DecodeError a
field key (JObject fields) = case lookup key fields of
    Nothing => Left (At key (Invalid "Missing field"))
    Just value => atKey key value
field _ _ = Left (Invalid "Expected object")

-- Missing and explicit null are distinct for partial updates: use Maybe a
-- as the field type when the client may clear the value with null.
export
optionalField : FromJSON a => String -> JSON -> Either DecodeError (Maybe a)
optionalField key (JObject fields) = case lookup key fields of
    Nothing => Right Nothing
    Just value => Just <$> atKey key value
optionalField _ _ = Left (Invalid "Expected object")
