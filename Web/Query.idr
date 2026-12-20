module Web.Query

import Data.List
import Data.List1
import Data.String
import public Web.URL

||| Decoded query keys with all their values in request order.
public export
Query : Type
Query =
    List (String, List String)

||| Decode query fields, grouping values by key in request order.
export
parseQuery : List Char -> Query
parseQuery raw =
    map (\(k, vs) => (k, reverse vs)) $ foldl add [] (forget (split (== '&') raw))
  where
    insertValue : String -> String -> Query -> Query
    insertValue k v [] = [(k, [v])]
    insertValue k v ((key, vs) :: rest) =
        if k == key then (key, v :: vs) :: rest
        else (key, vs) :: insertValue k v rest

    add : Query -> List Char -> Query
    add acc [] = acc
    add acc field =
        let (key, value) = break (== '=') field in
        insertValue (decodeField key) (decodeField (drop 1 value)) acc

||| Append encoded query pairs, preserving order and repeated keys.
export
withQuery : String -> List (String, String) -> String
withQuery path [] = path
withQuery path pairs = path ++ (if elem '?' (unpack path) then "&" else "?") ++
    joinBy "&" (map (\(k, v) => urlEncode k ++ "=" ++ urlEncode v) pairs)
