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

`Wrapped` adds the named object envelope. `DefaultFor` supplies a typed default when a field is missing and documents it in the schema. `OmitNothing` makes the outer `Maybe` mean absence rather than `null`: an edit field of type `Maybe (Maybe String)` can be omitted, cleared or set. See [ConduitModel.idr](Examples/ConduitModel.idr).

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

### One contract, two implementations

Import `Http` and `Control.App.Http.Derive` and enable `%language ElabReflection`. Put the shared API in its own module. A small example:

```idris
module Notes

import Http
import Control.App.Http.Derive
%language ElabReflection

public export
notes : API
notes = group "notes"
    [ GET "lookupNote" (nat "id") (optional (jsonOutput String 200))
    , authenticated [POST "writeNote" (jsonInput String) (jsonOutput String 201)] ]

%runElab deriveAPI "Notes" `{notes}
```

`deriveAPI` creates a `NotesClient` record and `connectNotes : Client -> NotesClient`. With `client = connectNotes transport`, `client.lookupNote 42` returns `ClientResult (Maybe String)`. A declared 404 is `Right Nothing`, not a transport failure. Use `url (named notes "lookupNote") 42` for a link, or `openAPI "Notes" "1.0" notes` for the OpenAPI 3.1 JSON document.

On the server, supply your own principal type and dependencies. Put the implementations in the same namespace as `bindAPI`:

```idris
module NotesServer

import Http
import Control.App.Http.Derive
import Notes
%language ElabReflection

Principal : Type
Principal = String

0 Needs : List Error -> Type
Needs e = Context Request e

%runElab declareHandlers `{notes} `{Principal} `{Needs}

lookupNote n = pure (if n == 1 then Just "first" else Nothing)

writeNote text = pure (context Principal ++ ": " ++ text)

api : Has [Context Request, State Route String, Exception NoRoute] e => Maybe Principal -> Api e
api viewer = serve viewer (%runElab bindAPI `{notes})
```

- The application authenticates the request and passes a verified `Just principal` or `Nothing`. `authenticated` makes the server require a principal and introduces `Context Principal` only for those handlers. Clients supply credentials through `withHeader`.
- `group` adds literal segments; `under` inherits any input, including captures. `</>` combines inputs into tuples, dropping literal segments: `s "articles" </> str "slug"` takes only the slug. `imap` maps a tuple to a record and back. `blank` takes no arguments.
- Each operation has a globally unique name, also used as the generated field, handler name and OpenAPI `operationId`. The client is flat even when paths are nested. Derivation rejects duplicate names, structurally duplicate routes, multiple bodies and ambiguous response codes.
- Reflection generates names and glue, not HTTP behavior. For explicit bindings, import `Control.App.Http.Contract`, use `call transport (named notes "lookupNote") 42` and pass a list of `Bind` values to `serve`. You can also omit `declareHandlers` and write handler signatures yourself.
- `textOutput 200` returns a plain-text `String`. For shorter paths, Conduit defines `fromString : String -> Input Skip` with `fromString = s` privately in its API module, so `GET "hello" "hello" (textOutput 200)` works without affecting clients.
- `jsonInput`, `jsonOutput` and `wrappedOutput` use `HasSchema`. `wrappedOutput ArticleInfo "article" 200` keeps the HTTP envelope while returning an `ArticleInfo` directly to callers. `bodyJSON` and `jsonAt` still accept explicit schemas. OpenAPI describes declared operations and framework responses, not arbitrary business errors thrown by handlers.

Unqualified names work when unambiguous. See [ContractTests.idr](ContractTests.idr) for the complete small example and compile-time checks.

### Scoped context

`context : (t : Type) -> Context t e => t` reads the value carried by an implicit argument. Idris resolves that argument by the requested type at compile time. No registry or handler reflection is involved. For frequently used dependencies, give them ordinary local names as in Conduit:

```idris
view : Context View e => View
view = context View

me : Context User e => User
me = context User
```

```idris
currentUser = pure (userInfo me)

feed (limit, offset) =
    page view limit offset (filter (\a => elem a.author me.follows) view.db.articles)
```

`view` is available through Conduit's shared `Needs`; `me` requires `Context User e`, which only `authenticated` operations receive. Trying to use `me` in a public handler fails to type-check. Use distinct wrapper types for different roles carrying the same underlying type.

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

`query Search` is short for `queryRecord Search`. When the record type is known, `queryFields` needs no argument. For example, Conduit's `imap` infers `Pagination` from its `PageBy` constructor.

`Find "Idris" Nothing 5` produces `/search?term=Idris&limit=5`. Plain fields are required, `Maybe` fields can be omitted, and defaults apply only to missing fields. Repeated or malformed values return 400. OpenAPI includes required flags and defaults. Use `deriveQuery` without defaults, or share defaults across records with `for_` as in [ConduitModel.idr](Examples/ConduitModel.idr).

### Conduit demo

```sh
idris2 -p contrib -p network -o conduit Examples/Conduit.idr
./build/exec/conduit
```

[Conduit](Examples/Conduit.idr) serves a RealWorld-style API at `http://127.0.0.1:8000/api`. Send `Content-Type: application/json` with JSON bodies. Register via `POST /api/users` with `{"user":{"username":"alice","email":"alice@example.test","password":"demo-only"}}`. Use the returned `user.token` as `Authorization: Token <token>` on subsequent requests.

Publish via `POST /api/articles` with `{"article":{"title":"Hello Idris","description":"Intro","body":"First post","tagList":["idris"]}}`. Use `article.slug` for edits, comments and favorites. List articles with `?tag=idris&limit=10&offset=0`. See [the in-memory walkthrough](Examples/ConduitTests.idr) for profiles, follows, feeds and ownership checks.

[Examples/ConduitAPI.idr](Examples/ConduitAPI.idr) is the single source of paths, methods, authentication requirements, inputs and success responses. [Examples/ConduitModel.idr](Examples/ConduitModel.idr) holds the typed requests and public response records. The flat client returns `UserInfo`, `Profile`, `ArticleInfo`, `ArticlePage`, `CommentInfo` and typed lists, not JSON trees. The contract already includes `/api`.

```idris
articleAuthor : Client -> String -> ClientResult String
articleAuthor client slug = do
    Right article <- (connectConduit client).article slug
        | Left err => pure (Left err)
    pure (Right article.author.username)
```

The default `./test.sh` uses the in-memory client. To run the same workflow over HTTP, start a **fresh** Conduit server as above, then in another terminal run the following with its printed port. This creates test users and creates, modifies and deletes test content.

```sh
idris2 -p contrib -p network -o conduit-tests Examples/ConduitTests.idr
./build/exec/conduit-tests 8000
```

**Local demo only:** use throwaway data. Authentication uses predictable demo tokens and in-memory password comparisons, not production credentials or JWT verification. The store assumes the sequential dev server and resets on restart.

### Routing and tests

Routes are tried in declaration order. Put literals such as `feed` before a catch-all `param`. A failed match restores the path for the next branch. A known path with no matching method returns 405 and an `Allow` header; an unknown path returns 404.

Run `./test.sh` from the repository root with Idris 2 (tested with 0.8.0). The tests run in memory without a listening socket. See [Tests.idr](Tests.idr) for examples of `perform`, `check` and `runTests` from `Control.App.Http.Test`. A failed check exits nonzero.

See the [review and roadmap](REVIEW.md) for the original findings and design direction.

### Current State

The native development server handles one request at a time. It reads a body according to `Content-Length` rather than waiting for EOF. It does not implement keep-alive or concurrent request handling. The earlier Chez load issue has not been re-tested at high concurrency:

```
ab -n 10000 -c 1000  'http://localhost:8000/hello/asd'
```

On node, it requires [prim__fork support](https://github.com/idris-lang/Idris2/pull/1238).
