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
            , capture String $ \name =>
                get $ pure $ ok $ "Hello, " ++ name ++ "!"
            ]
```

See more [Examples](Examples/).

### Build and Run Example

Prerequisites: `idris2`

```
./run.sh
```

[Hello](Examples/Hello.idr) serves `GET /hello`, `GET /hello/Ada%20Lovelace` and `POST /hello/post-here`. Its `GET /admin` route checks for the literal header `Authorization: Bearer demo`. This is a local example, not real authentication or JWT verification.

### Typed inputs and JSON

`import Http` exposes `FromParam`, `FromJSON` and `ToJSON`. Use the existing `Language.JSON` representation for JSON responses (`ok (toJSON value)`). A plain `ok "hello"` remains a text response. No extra packages are required.

```idris
import Http
import Data.Http.DeriveJSON
%language ElabReflection

public export
record Note where
    constructor MkNote
    body : String
    tags : List String

%runElab deriveJSON `{Note}

notes : Has [Context Request, State Route String, Exception NoRoute] e => Api e
notes = route "notes" $ post $ jsonBody Note $ \note =>
    pure (created (toJSON note))
```

`deriveJSON` derives `ToJSON`, `FromJSON`, and `HasSchema` together. `schemaOf Note` returns a JSON Schema object. For a record with existing codecs, use `deriveSchema` alone. These helpers support non-parameterized records with named fields. Derive nested records first. Lists and `Maybe` values compose automatically.

Fields are required by default; `Maybe a` allows `null`. Use `deriveJSONWith` to customize the wire representation. You can derive all models in one block after their declarations:

```idris
%runElab do
    deriveJSONWith [Wrapped "article", DefaultFor "tagList" `([])] `{Draft}
    deriveJSONWith [Wrapped "user", OmitNothing] `{UserEdit}
    for_ [`{Profile}, `{ArticleInfo}, `{ArticlePage}] deriveJSON
```

`Wrapped` adds the named object envelope. `DefaultFor` supplies a typed default when a field is missing and documents it in the schema. `OmitNothing` makes the outer `Maybe` mean absence rather than `null`: an edit field of type `Maybe (Maybe String)` can be omitted, cleared or set.

- `jsonBody` accepts `application/json` and `application/*+json` with optional parameters. Unsupported or missing media types return 415. Invalid JSON or fields return 400 before the handler runs. `textBody` passes through the raw body.
- `field` requires a key. `optionalField` distinguishes a missing key from an explicit `null` when decoding `Maybe (Maybe a)`. Arrays report the failing index. JSON numbers use `Double`; use strings for identifiers outside the safe integer range.
- `capture Nat` parses a decoded path segment; a mismatch tries the next route. `query`, `optionalQuery`, `queryDefault` and `requireHeader` infer their types from handlers. Invalid or repeated scalar query values return 400; use `Request.query` for multi-value inputs.
- `newContext` supplies an immutable, scoped value. Read it directly with `context Request` or as an `App` action with `getContext Request`. Use an explicit store for shared mutable state.

### HTTP client

`import Http` exposes an immutable `Client`. Use `httpClient` for a native HTTP connection or `localClient` with a `Request -> IO Response` handler for in-memory tests. The same calls work with either transport.

```idris
import Http

client : Client
client = withBasePath "/api" (httpClient (IPv4Addr 127 0 0 1, 8000))

articles : String -> ClientResult JSON
articles tag = getJSON client (withQuery "/articles" [("tag", tag), ("limit", "10")])

publish : String -> JSON -> ClientResult Response
publish token draft =
    let user = withHeader ("Authorization", "Token " ++ token) client in
    sendJSON user Post "/articles" (JObject [("article", draft)])
```

- `request client Get "/tags"`, `requestBody` and `sendJSON` return `IO (Either ClientError Response)`. HTTP statuses such as 404 remain `Right` responses. `expectJSON` checks for 2xx and decodes via `FromJSON`; `getJSON` combines those steps for GET.
- Base paths are prepended literally. Use a base without a trailing slash, request paths beginning with `/`, `urlEncode` for individual dynamic segments and `withQuery` for query pairs. `withHeader` returns a new client without changing the original.
- Native transport: plain HTTP/1.x over IPv4, UTF-8 text, one request per connection. Incoming headers are limited to 64 KiB and bodies to 8 MiB. No TLS, chunked encoding, redirects or socket timeouts. Use it with trusted local development services, not for internet credentials.

### Inferred inputs

When the surrounding type tells Idris what to parse, use `path` for captures and `queryFields` for a derived query record:

```idris
commentPath : Input (Arg (String, Nat))
commentPath = path "slug" </> s "comments" </> path "id"
```

In an inline route the contract _defines_ the types for the handler and client, so specify them there. `str "slug"` and `nat "id"` are short for `pathParam String "slug"` and `pathParam Nat "id"`. Use `pathParam` for other types.

### Query records

With `import Data.Http.DeriveQuery` and `%language ElabReflection`, derive the input from the record instead of writing both sides of an `imap`:

```idris
public export
record Search where
    constructor Find
    term : String
    tag : Maybe String
    limit : Nat

%runElab deriveQueryWith [("limit", `(20))] `{Search}

public export
searchAPI : API
searchAPI = GET "search" (s "search" </> query Search) (textOutput 200)
```

`query Search` is short for `queryRecord Search`. When the record type is known, `queryFields` needs no argument.

`Find "Idris" Nothing 5` produces `/search?term=Idris&limit=5`. Plain fields are required, `Maybe` fields can be omitted, and defaults apply only to missing fields. Repeated or malformed values return 400. OpenAPI includes required flags and defaults. Use `deriveQuery` without defaults, or share defaults across records with `for_`.

### Routing and tests

Routes are tried in declaration order. Put literals such as `feed` before a catch-all `param`. A failed match restores the path for the next branch. A known path with no matching method returns 405 and an `Allow` header; an unknown path returns 404.

Run `./test.sh` from the repository root with Idris 2 (tested with 0.8.0). The tests run in memory without a listening socket. See [Tests.idr](Tests.idr) for examples of `perform`, `check` and `runTests` from `Control.App.Http.Test`. A failed check exits nonzero.

### Current State

The native development server handles one request at a time. It reads a body according to `Content-Length` rather than waiting for EOF. It does not implement keep-alive or concurrent request handling. The earlier Chez load issue has not been re-tested at high concurrency:

```
ab -n 10000 -c 1000  'http://localhost:8000/hello/asd'
```

On node, it requires [prim__fork support](https://github.com/idris-lang/Idris2/pull/1238).
