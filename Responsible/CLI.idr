||| Command-line clients derived from an API description.
module Responsible.CLI

import public Responsible.Client
import Data.List
import Data.String
import System
import System.File

captures : Endpoint -> List String
captures op = mapMaybe (\case PathParam name _ => Just ("<" ++ name ++ ">"); _ => Nothing) op.input.parts

bodies : Endpoint -> List JSON
bodies op = mapMaybe (\case Body schema => Just schema; _ => Nothing) op.input.parts

||| Show the operation, positional arguments, named options and authentication marker.
export
usage : Endpoint -> String
usage op = unwords ([operationName op] ++ captures op ++ map (const "<JSON|->") (bodies op) ++
                    mapMaybe option op.input.parts ++ ["*" | protected op])
  where
    option : Part -> Maybe String
    option (QueryParam name False _) = Just ("[" ++ name ++ "=...]")
    option (QueryParam name True _) = Just (name ++ "=...")
    option (HeaderParam name _) = Just (name ++ "=...")
    option _ = Nothing

||| Decode path values, a JSON body, then key=value query and header arguments.
export
parseArgs : (op : Endpoint) -> List String -> Either String (HList op.args)
parseArgs op args = do
    let (path, rest) = splitAt (length (captures op)) args
    (body, options) <- case (bodies op, rest) of
        ([], _) => Right (the String "", rest)
        (_, json :: xs) => Right (json, xs)
        (_, []) => Left (usage op)
    req <- foldlM add (MkRequest op.verb "" [] [] body) options
    (values, []) <- op.input.read path req | _ => Left (usage op)
    pure values
  where
    add : Request -> String -> Either String Request
    add req arg = do
        let (k, '=' :: v) = break (== '=') (unpack arg) | _ => Left (usage op)
        let key = pack k
        let inQuery : Bool = any (\case QueryParam name _ _ => name == key; _ => False) op.input.parts
        let inHeader : Bool = any (\case HeaderParam name _ => toLower name == toLower key; _ => False) op.input.parts
        case (inQuery, inHeader) of
            (True, False) => Right ({ query $= (++ [(key, [pack v])]) } req)
            (False, True) => Right ({ headers $= (++ [(key, pack v)]) } req)
            (True, True) => Left ("Ambiguous argument: " ++ key)
            _ => Left ("Unknown argument: " ++ key)

readBody : Endpoint -> List String -> IO (List String)
readBody op args = do
    let (path, "-" :: rest) = splitAt (length (captures op)) args | _ => pure args
    if null (bodies op) then pure args else do
        Right json <- fRead stdin | Left err => die (show err)
        pure (path ++ (json :: rest))

||| Run an API as a CLI, reading `-` bodies from stdin and printing raw responses.
export
runCLI : {default "* requires authentication." note : String} -> API -> (Endpoint -> IO Client) -> IO ()
runCLI {note} api connect = do
    _ :: name :: args <- getArgs | _ => help
    when (name == "--help" || name == "-h") $ do help; exitSuccess
    let Just op = Responsible.API.lookup api name
        | Nothing => die ("Unknown operation: " ++ name ++ " (try --help)")
    when (args == ["--help"]) $ do
        putStrLn (usage op ++ "    " ++ show op.verb ++ " " ++ pathTemplate op)
        for_ (bodies op) printLn
        exitSuccess
    argv <- readBody op args
    let Right values = parseArgs op argv | Left err => die err
    Right r <- rawArgs !(connect op) op values | Left err => die (show err)
    unless (accepts op.output r.code) $ die ("HTTP " ++ show r.code ++ " " ++ r.body)
    unless (r.body == "") $ putStrLn r.body
  where
    help : IO ()
    help = do
        putStrLn "Usage: OPERATION [ARGS | --help]  (- reads JSON from stdin)"
        putStrLn (note ++ "\n")
        for_ api $ \op => putStrLn ("  " ++ usage op)
