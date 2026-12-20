module Control.App.Log

import Control.App

||| IO permission that carries through additional error layers.
public export
0 CanIO : List Error -> Type
CanIO = HasErr AppHasIO

||| Permission to write to a scoped logger without granting arbitrary IO.
export
data Log : List Error -> Type where [noHints]
    MkLog : CanIO e => (String -> IO ()) -> Log e

||| Keep the current logger when adding an error layer.
%hint export
mapLog : Log e -> Log (err :: e)
mapLog (MkLog write) = MkLog write

||| Use a message sink for the duration of an action.
export
withLogger : CanIO e => (String -> IO ()) -> (Log e => App {l} e a) -> App {l} e a
withLogger write app = app @{MkLog write}

||| Log a string as supplied.
export
logStr : Log e => String -> App {l} e ()
logStr @{MkLog write} msg = primIO (write msg)

||| Log a value using its `Show` instance.
export
log : (Log e, Show a) => a -> App {l} e ()
log x = logStr (show x)
