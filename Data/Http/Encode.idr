module Data.Http.Encode

import Language.JSON


||| Render a response body and choose its media type.
public export
interface Encode a where
    ||| Render the response body as text.
    encode : a -> String
    ||| Return the media type, defaulting to UTF-8 plain text.
    contentType : a -> String
    contentType _ = "text/plain; charset=utf-8"


export
Encode JSON where
    encode = show
    contentType _ = "application/json"


export
Encode String where
    encode = id
