# Responsible: HTTP API review

Baseline: `97393bb`, Idris 2 0.8.0. This is a review snapshot, not a list of current failures. The ongoing error work is out of scope.

## Direction

Keep the small `routes` / `param` / `get` DSL for everyday code. Make typed HTTP contracts the reason to choose Responsible for larger applications. The best existing pieces are `Control.App` effect tracking, function middleware, scoped contexts, and a router that can run without sockets. `Context` plays the role of a Reader environment; a context becomes evidence of authorization only when its construction is appropriately restricted.

## Baseline findings

Isolated parser, router and encoder checks showed:

- `GET /hello/Ada?lang=en` kept the query in the path and left `query` empty. The header separator leaked into the body, even for GET.
- `/post` before `/posts` caused a 404 for `/posts`. Splitting POST and GET across sibling `route "posts"` blocks also changed the result compared with grouping them. Literal prefix matching and shared mutable route state made alternatives interfere.
- `/articles/feed` hit the earlier slug capture in the Conduit example. With executable alternatives, declare specific paths before general ones; trying both handlers to rank them could repeat effects.
- An unsupported method on a known endpoint returned 404 rather than 405 with `Allow`.
- JSON and text lacked automatic media types. The native server prepared a length header but serialized the original response; lengths must count encoded bytes, not characters.

## Roadmap

1. **Trust the basics.** Lock down routing, query and body boundaries, header semantics, response encoding and method handling with in-memory regression tests. Add typed captures, query records and validated JSON body decoding. Ship a runnable CRUD example and CI that checks supported examples.
2. **Separate transport from application logic.** Keep request normalization and response semantics shared across adapters. Use a mature HTTP transport or implement bounded incremental framing, complete writes, timeouts, concurrency, streaming and graceful shutdown. Support configurable addresses and real CORS preflight. Keep mock authentication clearly separate from production providers.
3. **Describe the API once.** Add an optional inspectable `Endpoint` description alongside `Api e`. For `GET /articles/:slug/comments/:id`, derive a handler taking `ArticleSlug` and `CommentId`, requiring the declared viewer capability and returning only a JSON comment or a declared not-found result. Interpret that description as a router, URL builder, typed client, OpenAPI document and contract tests. Detect duplicate routes and define literal priority before dispatch, not by executing handlers.
4. **Make adoption easy.** Keep hello world short, document compiler/backend support and package installation, and add request IDs, logging, metrics and test contexts. Defer WebSockets, multipart and other specialized features until ordinary JSON APIs are dependable. Keep persistence and authentication providers outside the core.

The guiding constraints: simple endpoints stay simple, validated data reaches business logic, and users never have to maintain a second description of the same API.
