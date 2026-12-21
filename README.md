# Responsible

One Idris 2 HTTP API description for typed handlers, clients, URLs and OpenAPI 3.1.

[Docs](https://brainrake.github.io/responsible/) · [Hello](Examples/HelloAPI.idr) · [Conduit](Examples/Conduit/API.idr)

`nix build` builds, tests and generates docs on x86_64 Linux.

Experimental: plain HTTP. Chez runs handlers concurrently; synchronize shared state. Conduit authentication is for demos only.
