# Responsible

Describe an HTTP API once in Idris 2. Use it for server handlers, a typed client, URLs and OpenAPI 3.1.

[API reference](https://brainrake.github.io/responsible/) · Build locally with `idris2 --mkdoc responsible.ipkg`.

## Quick start

On x86_64 Linux, `nix build -L` builds the library, runs the tests and generates `result/docs`.

Without Nix, use Idris 2 (tested with 0.8.0), `contrib` and `network`.

```sh
./test.sh   # Run the in-memory tests
./run.sh    # Build and start Hello
```

Open [localhost:8000/hello/Ada](http://127.0.0.1:8000/hello/Ada) or use the port printed by the server. Compare [Hello](Examples/Hello.idr) (plain routes) with [HelloAPI](Examples/HelloAPI.idr) (same routes, generated client). [HelloNode](Examples/HelloNode.idr) uses the optional `../idris-nodejs` checkout.

[Basic](Examples/Basic.idr) is a minimal standalone greeting.

## Modules

- `Responsible` — typed APIs, handlers, clients, derivation and OpenAPI.
- `Responsible.API` — describe endpoints and render URLs without either runtime.
- `Network.HTTP` — plain HTTP clients and servers. `Application e` is a handler; `API` is a list of endpoints.
- `Data.JSON`, `Web.URL`, `Web.Query` and `Web.Param` — reusable codecs.

## Shared API

[HelloAPI](Examples/HelloAPI.idr) and [Conduit](Examples/Conduit/Server.idr) define one `ServerSpec`. Use `%runElab declareAPI server` before the handlers and `%runElab exportAPI "api" server` after them.

Prefix an operation or list of routes with `</>`. Use `segment "notes"` for a literal segment, or import `Responsible.API.Literals` to write just `"notes"`. End each route with a verb, operation name and output.

`POST` and `PUT` take a JSON body type before the output: `POST "publish" Draft (json Article 201)`. Use `()` for no body, as in `POST "follow" () (json Profile 200)`. This adds no client or handler argument.

With `Server`, every handler can read `context (Maybe User)` for a `User` principal. Only `authenticated` routes also get `context User`; anonymous requests to them return 401.

Use `deriveClient` for a standalone client:

```idris
module Notes

import Responsible
import Responsible.API.Literals

%language ElabReflection

public export
notes : API
notes = "notes" </> nat "id" </> GET "lookupNote" (optional (json String 200))

%runElab deriveClient "Notes" `{notes}
```

`(connectNotes client).lookupNote 42` calls `GET /notes/42` and returns `Result (Maybe String)`. A 404 becomes `Right Nothing`. See [Tests/API.idr](Tests/API.idr) for the matching server and `openAPI "Notes" "1.0" notes` for the API document.

## Conduit Example

[API and models](Examples/Conduit/API.idr) · [Store](Examples/Conduit/Store.idr) · [Handlers](Examples/Conduit/Server.idr) · [Client tests](Tests/Conduit.idr)

```sh
idris2 -p contrib -p network -o conduit Examples/Conduit/Server.idr
./build/exec/conduit
```

**Experimental.** The native server handles one request at a time over plain HTTP. Conduit uses demo authentication. Use throwaway data only.
