module Control.App.Context

import Control.App

-- Resolve a scoped value by type, never by constructing evidence from a bare t.
export
data Context : (t : Type) -> List Error -> Type where [search t, noHints]
    MkContext : t -> Context t e

%hint export
mapContext : Context t e -> Context t (eff :: e)
mapContext (MkContext val) = MkContext val

export
context : (t : Type) -> Context t e => t
context t @{MkContext val} = val

export
getContext : (t : Type) -> Context t e => App {l} e t
getContext t = pure (context t)

export
newContext : t -> (p : Context t e => App {l} e a) -> App {l} e a
newContext val prog = prog @{MkContext val}
