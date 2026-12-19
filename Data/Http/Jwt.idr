module Data.Http.Jwt

import Data.List
import Data.Maybe
import Data.Http.Header
import Data.Http.Encode
import Control.App


||| A demo token, not a verified identity.
public export
data Token = 
    MkToken String

export
Encode Token where
    encode _ = "FAKE"


||| Wrap a username without signing it; for demos only.
export
genToken : String -> String -> Token
genToken privateKey username =
    --TODO
    MkToken username


||| Demo stub that accepts any string without verifying a JWT.
export
parseJwt : String -> Maybe Token
parseJwt str =
    Just (MkToken "FAKE")
