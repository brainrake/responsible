# Responsible

Describe an HTTP API once in Idris 2. Use the same contract for server handlers, a typed client, URLs and OpenAPI 3.1.

[API reference](https://brainrake.github.io/responsible/) · Build locally with `idris2 --mkdoc responsible.ipkg`.

## Quick start

On x86_64 Linux, `nix build -L` builds the library, runs the tests and generates `result/docs`.

Without Nix, use Idris 2 (tested with 0.8.0), `contrib` and `network`.

```sh
./test.sh   # Run the in-memory tests
./run.sh    # Build and start Hello
```

Open [localhost:8000/hello/Ada](http://127.0.0.1:8000/hello/Ada) or use the port printed by the server. Compare [Hello](Examples/Hello.idr) (plain routes) with [HelloAPI](Examples/HelloAPI.idr) (same routes, generated client). [HelloNode](Examples/HelloNode.idr) uses the optional `../idris-nodejs` checkout.

[Basic](Examples/Basic.idr) is a minimal standalone greeting. [Pokepeare](Examples/Pokepeare.idr) serves `/pokemon/bulbasaur` and uses `curl` 7.82+ for HTTPS calls to PokéAPI and Fun Translations. The latter is rate-limited.

```sh
idris2 -p contrib -p network -o pokepeare Examples/Pokepeare.idr
./build/exec/pokepeare -i 127.0.0.1 -p 8001
```

## Shared contract

[HelloAPI](Examples/HelloAPI.idr) and [Conduit](Examples/Conduit/Server.idr) define one `ServerSpec`. Use `%runElab declareAPI server` before the handlers and `%runElab exportAPI "api" server` after them.

Use `deriveAPI` for a standalone client:

```idris
module Notes

import Http
import Control.App.Http.Derive
%language ElabReflection

public export
notes : API
notes = group "notes"
    [ GET "lookupNote" (nat "id") (optional (jsonOutput String 200)) ]

%runElab deriveAPI "Notes" `{notes}
```

`(connectNotes client).lookupNote 42` calls `GET /notes/42` and returns `ClientResult (Maybe String)`. A 404 becomes `Right Nothing`. See [ContractTests.idr](ContractTests.idr) for the matching server and `openAPI "Notes" "1.0" notes` for the API document.

## Conduit

[Models](Examples/Conduit/Model.idr) · [Contract](Examples/Conduit/API.idr) · [Store](Examples/Conduit/Store.idr) · [Handlers](Examples/Conduit/Server.idr) · [Client tests](Examples/Conduit/Tests.idr)

Generated handlers can read `context Request` and throw a `Response`. Conduit adds `Context View` and `CanIO` via `ConduitEffects`. Its dispatcher takes `Maybe User`; only protected handlers receive `Context User`.

```sh
idris2 -p contrib -p network -o conduit Examples/Conduit/Server.idr
./build/exec/conduit
```

**Experimental.** The native server handles one request at a time over plain HTTP. Conduit uses demo authentication. Use throwaway data only.
