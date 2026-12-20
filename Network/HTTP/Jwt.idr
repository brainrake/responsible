module Network.HTTP.Jwt

import Network.HTTP.Types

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
