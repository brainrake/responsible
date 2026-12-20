module Examples.Pokepeare

import Network.HTTP
import Data.String
import System
import System.File

-- The native transport is plain HTTP. Use curl for these two HTTPS origins.
https : String -> Client
https origin = localClient $ \req => do
    let args = ["curl", "-q", "-sS", "--max-time", "10", "--max-filesize", "2097152",
                "--write-out", "%{http_code}"]
    let body = if req.method == Post then ["--json", req.body] else []
    Right pipe <- Escaped.popen (args ++ body ++ [origin ++ req.path]) Read
        | Left _ => pure badGateway
    output <- fRead pipe
    0 <- pclose pipe | _ => pure badGateway
    let Right raw = output | Left _ => pure badGateway
    let text = trim raw
    let size = strLength text - 3
    if size < 0 then pure badGateway else
        pure (MkResponse (cast (strSubstr size 3 text)) [] (strSubstr 0 size text))

fetch : (CanIO e, Exception Response e) => ClientResult Response -> App e JSON
fetch call = do
    result <- primIO call
    let Right value = the (Either ClientError JSON) (result >>= expectJSON)
        | Left (UnexpectedStatus r) => throw (if r.code == 404 then notFound else badGateway)
        | Left _ => throw badGateway
    pure value

nested : String -> String -> JSON -> Either DecodeError String
nested outer inner json = field outer json >>= field inner

english : JSON -> Maybe String
english entry = do
    let Right "en" = nested "language" "name" entry | _ => Nothing
    let Right text = the (Either DecodeError String) (field "flavor_text" entry) | _ => Nothing
    pure (unwords (words text))

translate : (CanIO e, Exception Response e) => Client -> Client -> String -> Application e
translate dex translator name = do
    pokemon <- fetch (request dex Get ("/pokemon/" ++ urlEncode name ++ "/"))
    let Right species = nested "species" "name" pokemon | _ => throw badGateway
    info <- fetch (request dex Get ("/pokemon-species/" ++ urlEncode species ++ "/"))
    let Right entries = the (Either DecodeError (List JSON)) (field "flavor_text_entries" info)
        | _ => throw badGateway
    let text :: _ = mapMaybe english entries | [] => throw badGateway
    result <- fetch (sendJSON translator Post "/translate/shakespeare.json" (JObject [("text", JString text)]))
    let Right desc = nested "contents" "translated" result | _ => throw badGateway
    pure (ok (JObject [("name", JString name), ("description", JString desc)]))

||| Translate a Pokémon's English description using the supplied clients.
export
pokepeare : (Routing e, CanIO e) => Client -> Client -> Application e
pokepeare dex translator = with Network.HTTP.Route.get do
    route "pokemon" $ capture String $ \name => get $ respond $ translate dex translator name

address : List String -> String -> String -> Maybe NetworkAddress
address [] host port = networkAddressFromString (host ++ ":" ++ port)
address ("-i" :: host :: rest) _ port = address rest host port
address ("-p" :: port :: rest) host _ = address rest host port
address _ _ _ = Nothing

main : IO ()
main = do
    args <- getArgs
    let Just addr = address (drop 1 args) "127.0.0.1" "8000"
        | Nothing => die "Usage: pokepeare [-i IPv4] [-p PORT]"
    let dex = https "https://pokeapi.co/api/v2"
    let translator = https "https://api.funtranslations.com"
    run $ devServer addr (pokepeare dex translator)
