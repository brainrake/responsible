module Responsible.API.Auth

import Network.HTTP.BasicAuth
import Network.HTTP.Middleware
import Network.HTTP.Wire
import Data.String

||| Basic with a realm, Bearer, or an API key in a named header.
public export
data AuthScheme = Basic String | Bearer | ApiKey String

public export
Eq AuthScheme where
    Basic a == Basic b = a == b
    Bearer == Bearer = True
    ApiKey a == ApiKey b = a == b
    _ == _ = False

||| Basic takes a username and password; token schemes take one string.
public export
AuthFn : AuthScheme -> Type -> Type
AuthFn (Basic _) result = String -> String -> result
AuthFn _ result = String -> result

validBearer : String -> Bool
validBearer token =
    let (body, padding) = break (== '=') (unpack token) in
    not (null body) && all valid body && all (== '=') padding
  where
    valid : Char -> Bool
    valid c = ord c < 128 && (isAlphaNum c || elem c (unpack "-._~+/"))

||| Encode credentials for the selected scheme, rejecting invalid input.
export
authHeader : (scheme : AuthScheme) -> AuthFn scheme (Maybe Header)
authHeader (Basic _) = basicAuthorization
authHeader Bearer = \token => if validBearer token then Just ("Authorization", "Bearer " ++ token) else Nothing
authHeader (ApiKey name) = \key => do
    guard (key /= "" && trim key == key && validHeader (name, key))
    pure (name, key)

||| Pass well-formed credentials to the application verifier, never treating them as proof.
export
verifyAuth : (scheme : AuthScheme) -> AuthFn scheme (App e (Maybe principal)) -> Headers -> App e (Maybe principal)
verifyAuth (Basic _) verify hs = case basicCredentials hs of
    Just (user, password) => verify user password
    Nothing => pure Nothing
verifyAuth Bearer verify hs = case authorization "Bearer" hs of
    Just token => if validBearer token then verify token else pure Nothing
    Nothing => pure Nothing
verifyAuth (ApiKey name) verify hs = case credentialHeader name hs of
    Just key => verify key
    Nothing => pure Nothing

||| Return the scheme's challenge when a protected route has no verified principal.
export
challenge : AuthScheme -> Response
challenge (Basic realm) = basicChallenge realm
challenge Bearer = setResponseHeader ("WWW-Authenticate", "Bearer") unauthorized
challenge (ApiKey _) = unauthorized
