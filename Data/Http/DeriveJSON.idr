module Data.Http.DeriveJSON

import public Data.Http.Schema
import public Data.Http.DeriveRecord
import Data.List
import Data.Maybe

%language ElabReflection

||| Configure an envelope, omission of absent fields or a field default.
public export
data JSONOption = Wrapped String | OmitNothing | DefaultFor String TTImp

||| Encode a present field or omit it when absent.
public export
provided : ToJSON a => String -> Maybe a -> List (String, JSON)
provided key Nothing = []
provided key (Just value) = [(key, toJSON value)]

||| Decode a field using the fallback only if the key is missing.
public export
fieldOr : FromJSON a => String -> a -> JSON -> Either DecodeError a
fieldOr key fallback json = fromMaybe fallback <$> optionalField key json

||| Attach a typed default to an object schema.
public export
withDefault : ToJSON a => a -> JSON -> JSON
withDefault x (JObject props) = JObject (("default", toJSON x) :: props)
withDefault _ other = other

||| Require a JSON object before running the decoder.
public export
readObject : (JSON -> Either DecodeError a) -> JSON -> Either DecodeError a
readObject decode json@(JObject _) = decode json
readObject _ _ = Left (Invalid "Expected object")

||| Decode a value inside a named object field, retaining its error path.
public export
readWrapped : String -> (JSON -> Either DecodeError a) -> JSON -> Either DecodeError a
readWrapped key decode json = do
    inner <- field key json
    case decode inner of
        Left err => Left (At key err)
        Right x => Right x

-- Keep all three interpretations together when a field's omission policy changes.
record Property where
    constructor Prop
    key : String
    required : Bool
    description : TTImp
    emit : TTImp
    read : TTImp


list : List TTImp -> TTImp
list = foldr (\x, xs => app `((::)) [x, xs]) `([])


defaults : List JSONOption -> List (String, TTImp)
defaults = mapMaybe (\case DefaultFor k x => Just (k, x); _ => Nothing)

property : List JSONOption -> String -> TTImp -> Property
property opts key ty =
    let label = strLit key
        x = var ("value_" ++ key)
        obj = var "inputObject"
        output = list [app `(MkPair) [label, app `(toJSON) [x]]]
        fallback = lookup key (defaults opts)
    in case (fallback, innerMaybe ty, any omit opts) of
        (Just def, _, _) => Prop key False (app `(withDefault) [app `(the) [ty, def], app `(schemaOf) [ty]])
            output (app `(fieldOr) [label, def, obj])
        (Nothing, Just inner, True) => Prop key False (app `(schemaOf) [inner])
            (app `(provided) [label, x]) (app `(optionalField) [label, obj])
        _ => Prop key True (app `(schemaOf) [ty]) output (app `(field) [label, obj])
  where
    omit : JSONOption -> Bool
    omit OmitNothing = True
    omit _ = False


derive : Bool -> List JSONOption -> Name -> Elab ()
derive codecs opts source = do
    (name, ctor, propsIn) <- inspectRecord source (map fst (defaults opts))
    let fields = map (uncurry (property opts)) propsIn
    let keys = map key fields
    let wrappers = mapMaybe (\case Wrapped k => Just k; _ => Nothing) opts
    when (length wrappers > 1) $ fail "Only one JSON wrapper is allowed"
    let ty = IVar EmptyFC name
    let suffix = show (dropNS name)
    let props = list (map (\p => app `(MkPair) [strLit p.key, p.description]) fields)
    let required = list (map strLit [p.key | p <- fields, p.required])
    let schema = app `(objectSchema) [props, required]
    let description = foldr (\k, s => app `(envelopeSchema) [strLit k, s]) schema wrappers
    hint ("schemaFor" ++ suffix) (app `(HasSchema) [ty]) (app `(MkSchema) [description])
    when codecs $ do
        let con = IVar EmptyFC ctor
        let pat = foldl (IApp EmptyFC) con (map (\k => var ("value_" ++ k)) keys)
        let output = foldr (\p, xs => app `((++)) [p.emit, xs]) `([]) fields
        let json = foldr (\k, x => app `(JObject) [list [app `(MkPair) [strLit k, x]]]) (app `(JObject) [output]) wrappers
        let encode = lambda1 "inputRecord" (ICase EmptyFC [] (var "inputRecord") ty [PatClause EmptyFC pat json])
        let decode = foldl (\f, p => app `((<*>)) [f, p.read]) (app `(pure) [con]) fields
        let read = app `(readObject) [lambda1 "inputObject" decode]
        let wrapped = foldr (\k, f => app `(readWrapped) [strLit k, f]) read wrappers
        hint ("encodeFor" ++ suffix) (app `(ToJSON) [ty]) (app `(MkToJSON) [encode])
        hint ("decodeFor" ++ suffix) (app `(FromJSON) [ty]) (app `(MkFromJSON) [wrapped])

||| Generate a record schema without replacing existing codecs.
export
deriveSchema : Name -> Elab ()
deriveSchema = derive False []

||| Derive record codecs and a schema with custom field and envelope rules.
export
deriveJSONWith : List JSONOption -> Name -> Elab ()
deriveJSONWith = derive True

||| Derive JSON codecs and a schema for a non-parameterized record.
export
deriveJSON : Name -> Elab ()
deriveJSON = deriveJSONWith []
