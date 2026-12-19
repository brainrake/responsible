module Control.App.Log

import Control.App


||| Write log messages from an application action.
public export
interface Log e where
    ||| Log a string as supplied.
    logStr : String -> App {l} e ()

    ||| Log a value using its `Show` instance.
    log : Show a => a -> App {l} e () 
    log x = logStr (show x)


export
PrimIO e => Log e where
    logStr str = primIO $ putStrLn str


-- export
-- Log e => Log (e' :: e) where
--     logStr = logStr
