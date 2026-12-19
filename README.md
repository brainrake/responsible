# `responsible`
`responsible` is an Idris2 HTTP RESTful API server.

This is experimental code. Don't use it for anything important.


### Motivating example

```
import Http

main : IO ()
main = with Control.App.Http.Route.get do
    run $ devServer "127.0.0.1:8000" $
        routes "hello" 
            [ get $ pure $ ok "Hello, Http!"
            , param $ \name => 
                get $ pure $ ok $ "Hello, " ++ name ++ "!"
            ]         
```

See more [Examples](Examples/).

### Build and Run Example

Prerequisites: `idris2`

```
./run.sh
```

- `newContext` supplies an immutable, scoped value. Read it directly with `context Request` or as an `App` action with `getContext Request`. Use an explicit store for shared mutable state.

### Routing and tests

Routes are tried in declaration order. Put literals such as `feed` before a catch-all `param`. A failed match restores the path for the next branch. A known path with no matching method returns 405 and an `Allow` header; an unknown path returns 404.

Run `./test.sh` from the repository root with Idris 2 (tested with 0.8.0). The tests run in memory without a listening socket. See [Tests.idr](Tests.idr) for examples of `perform`, `check` and `runTests` from `Control.App.Http.Test`. A failed check exits nonzero.

### Current State

The native development server handles one request at a time. It reads a body according to `Content-Length` rather than waiting for EOF. It does not implement keep-alive or concurrent request handling. The earlier Chez load issue has not been re-tested at high concurrency:

```
ab -n 10000 -c 1000  'http://localhost:8000/hello/asd'
```

On node, it requires [prim__fork support](https://github.com/idris-lang/Idris2/pull/1238).
