# Responsible

Describe an HTTP API once in Idris 2. Derive typed handlers, a client, URLs and OpenAPI 3.1.

```idris
notes : API
notes = "notes" </> nat "id" </> GET (optional (json String 200))
```

`GET /notes/:id` gives both handler and client the name `getNotesById`. Override it with `GET {name = "lookupNote"}`.

[API reference](https://brainrake.github.io/responsible/) · [Hello](Examples/HelloAPI.idr) · [Conduit API](Examples/Conduit/API.idr) · [Handlers](Examples/Conduit/Server.idr) · [Client tests](Tests/Conduit.idr)

`nix build` builds, tests and generates docs on x86_64 Linux. With Idris 2, `contrib` and `network`, run `./test.sh` or start [Hello](http://127.0.0.1:8000/hello/Ada) with `./run.sh`.

**Experimental:** the native server handles one request at a time over plain HTTP. Conduit uses demo authentication only.
