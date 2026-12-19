module Control.App.Context

import Control.App

-- Resolve a scoped value by type, never by constructing evidence from a bare t.
||| A value of type `t` available in the current scope.
export
data Context : (t : Type) -> List Error -> Type where [search t, noHints]
    MkContext : t -> Context t e

||| Keep a scoped value available when adding an effect.
%hint export
mapContext : Context t e -> Context t (eff :: e)
mapContext (MkContext val) = MkContext val

||| Read a scoped value directly by type.
export
context : (t : Type) -> Context t e => t
context t @{MkContext val} = val

||| Read a scoped value as an `App` action.
export
getContext : (t : Type) -> Context t e => App {l} e t
getContext t = pure (context t)

||| Supply a value for the duration of an action.
export
newContext : t -> (p : Context t e => App {l} e a) -> App {l} e a
newContext val prog = prog @{MkContext val}
