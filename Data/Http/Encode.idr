module Data.Http.Encode

import Language.JSON


public export
interface Encode a where
    encode : a -> String
    contentType : a -> String
    contentType _ = "text/plain; charset=utf-8"


export
Encode JSON where
    encode = show
    contentType _ = "application/json"


export
Encode String where
    encode = id
