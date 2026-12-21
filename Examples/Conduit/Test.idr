module Examples.Conduit.Test

import Responsible
import Tests.Support
import Data.List
import Data.String
import Examples.Conduit.API
import Examples.Conduit.Server
import Examples.Conduit.Store
import System

%language ElabReflection

%runElab deriveClient "Conduit" `{endpoints}

success : Result a -> IO a
success action = do
    Right result <- action | Left err => die (show err)
    pure result

checkError : String -> Int -> Result a -> IO Bool
checkError name expected action = do
    Left (UnexpectedStatus r) <- action
        | Left err => die (name ++ ": " ++ show err)
        | Right _ => die (name ++ ": expected HTTP " ++ show expected ++ ", got success")
    check name expected r.code

value : FromJSON a => JSON -> List String -> IO a
value json keys = do
    let Right x = descend keys json | Left err => die ("Expected " ++ show keys ++ ": " ++ show err)
    pure x
  where
    descend : FromJSON b => List String -> JSON -> Either DecodeError b
    descend [] json = fromJSON json
    descend (k :: ks) json = field k json >>= descend ks

responseProperties : JSON -> String -> IO JSON
responseProperties spec path =
    value spec ["paths", path, "get", "responses", "200", "content", "application/json", "schema", "properties"]

checkStringArray : String -> JSON -> IO Bool
checkStringArray name schema = do
    check name (the String "array", the String "string")
          (!(value schema ["type"]), !(value schema ["items", "type"]))

articleKeys : List String
articleKeys = ["author", "body", "createdAt", "description", "favorited", "favoritesCount",
               "slug", "tagList", "title", "updatedAt"]

checkArticleWire : Client -> String -> IO Bool
checkArticleWire client slug = do
    r <- success (request client Get ("/api/articles/" ++ urlEncode slug))
    let Right json = the (Either ClientError JSON) (expectJSON r) | Left err => die (show err)
    article <- the (IO JSON) (value json ["article"])
    let JObject props = article | _ => die "Expected article to be an object"
    let withoutTags = JObject (filter ((/= "tagList") . fst) props)
    let Left (At "tagList" _) = fromJSON {a = Article} withoutTags
        | _ => die "Article responses must require tagList even though drafts default it"
    profile <- the (IO JSON) (value article ["author"])
    let JObject fields = profile | _ => die "Expected article.author to be an object"
    let keys = sort (map fst fields)
    check "wire: flat article and public author profile only"
          (200, articleKeys, slug, the String "alice", False, ["bio", "following", "image", "username"])
          (r.code, sort (map fst props), !(value article ["slug"]), !(value profile ["username"]),
           !(value profile ["following"]), keys)

feedSummary : Article -> (String, String, Bool)
feedSummary a = (a.slug, a.author.username, a.author.following)

checkDocs : Client -> IO ()
checkDocs client = do
    docs <- success (request client Get "/docs")
    schema <- success (request client Get "/openapi.json")
    let Right spec = the (Either ClientError JSON) (expectJSON schema) | Left err => die (show err)
    articleProps <- responseProperties spec "/api/articles/{slug}"
    tagsProps <- responseProperties spec "/api/tags"
    draftSchema <- the (IO JSON) (value spec ["paths", "/api/articles", "post", "requestBody", "content",
                                             "application/json", "schema", "properties", "article"])
    runTests
        [ do r <- success (request client Get "/")
             check "welcome links to docs" (200, True) (r.code, isInfixOf #"href="/docs""# r.body)
        , check "Swagger UI" (200, Just "text/html; charset=utf-8") (docs.code, lookupHeader "Content-Type" docs.headers)
        , check "Conduit uses an Authorization API key" (the String "apiKey")
                !(value spec ["components", "securitySchemes", "Authorization", "type"])
        , check "Swagger uses a small integer example" (the (List Nat) [1])
                !(value articleProps ["article", "properties", "favoritesCount", "examples"])
        , do [tag, _, _, limit, offset] <- the (IO (List JSON)) (value spec ["paths", "/api/articles", "get", "parameters"])
                 | _ => die "Expected five query parameters"
             check "OpenAPI query names, optionality and numeric defaults"
                   (the String "tag", False, the String "limit", False, the Nat 20, the Nat 0)
                   (!(value {a=String} tag ["name"]), !(value tag ["required"]),
                    !(value {a=String} limit ["name"]), !(value limit ["required"]),
                    !(value limit ["schema", "default"]), !(value offset ["schema", "default"]))
        , do JObject follow <- the (IO JSON) (value spec ["paths", "/api/profiles/{username}/follow", "post"])
                 | _ => die "Expected a follow operation"
             check "bodyless POST omits OpenAPI requestBody" False (elem "requestBody" (map fst follow))
        , check "OpenAPI POST default and login override" (the String "HTTP 201", the String "HTTP 200")
                (!(value spec ["paths", "/api/users", "post", "responses", "201", "description"]),
                 !(value spec ["paths", "/api/users/login", "post", "responses", "200", "description"]))
        , check "OpenAPI respects the explicit operation name" (the String "publish")
                !(value spec ["paths", "/api/articles", "post", "operationId"])
        , check "OpenAPI comment operation" (the String "putCommentsById")
                !(value spec ["paths", "/api/articles/{slug}/comments/{id}", "put", "operationId"])
        , check "OpenAPI article author username" (the String "string")
                !(value articleProps ["article", "properties", "author", "properties", "username", "type"])
        , check "OpenAPI requires all flat article fields" articleKeys
                (sort !(value articleProps ["article", "required"]))
        , checkStringArray "OpenAPI article tagList" !(value articleProps ["article", "properties", "tagList"])
        , checkStringArray "OpenAPI tags" !(value tagsProps ["tags"])
        , check "OpenAPI required draft fields" (the (List String) ["title", "description", "body"])
                !(value draftSchema ["required"])
        , check "OpenAPI draft tag default" (the (List String) [])
                !(value draftSchema ["properties", "tagList", "default"])
        ]

checkInputs : Client -> IO ()
checkInputs client = do
    runTests
        [ check "literal path takes no argument" "/api/articles/feed?limit=10&offset=0"
                (url (named endpoints "getFeed") (MkPagination 10 0))
        , check "derived filters omit absent fields" "/api/articles?tag=a%2Bb&limit=5&offset=2"
                (url (named endpoints "getArticles") (MkFilters (Just "a+b") Nothing Nothing 5 2))
        , do let Right ([MkFilters tag author fan limit offset], []) =
                    (query Filters).read [] (requestFromTarget Get "/api/articles?author=alice" [] "")
                    | _ => die "Failed to decode article filters"
             check "derived pagination defaults" (Nothing, Just "alice", Nothing, 20, 0) (tag, author, fan, limit, offset)
        , do r <- success (request client Get "/api/articles?limit=oops")
             check "invalid limit is not a default" 400 r.code
        , do r <- success (request client Get "/api/articles?tag=a&tag=b")
             check "repeated optional query field" 400 r.code
        , do let Right draft = the (Either DecodeError Draft) (decodeJSON #"{"article":{"title":"A","description":"B","body":"C"}}"#)
                 | Left err => die (show err)
             check "missing tagList defaults to empty" [] draft.tagList
        , do let Left err = the (Either DecodeError Draft) (decodeJSON #"{"article":{"title":"A","description":"B","body":"C","tagList":[42]}}"#)
                 | Right _ => die "Invalid tag was accepted"
             check "derived errors retain the nested field and index" "article: tagList: 0: Expected string" (show err)
        , check "patch omission and explicit null on the wire" #"{"user":{"bio":null}}"#
                (show (toJSON (MkUserEdit Nothing Nothing Nothing (Just Nothing) Nothing)))
        , check "named comment URL" "/api/articles/hello%20world/comments/42"
                (url (named endpoints "getCommentsById") "hello world" 42)
        , check "profile URL" "/api/profiles/alice" (url (named endpoints "getProfilesByUsername") "alice")
        ]

checkCreation : Client -> ConduitClient -> Article -> Comment -> IO ()
checkCreation client guest article comment = do
    let slug = article.slug
    let commentId = comment.id
    runTests
        [ check "generated GET hello" "Hello, Http! /api/hello" !(success guest.getHello)
        , check "creation uses one timestamp per item" (article.createdAt, comment.createdAt)
                (article.updatedAt, comment.updatedAt)
        , check "published article" ("Hello Idris", ["idris"], "alice")
                (article.title, article.tagList, article.author.username)
        , checkArticleWire client slug
        , do r <- success (guest.getCommentsById slug commentId)
             check "Conduit: create users, article and comment" ("Nice", "bob") (r.body, r.author.username)
        , do cs <- success (guest.getComments slug)
             check "comments include the reader's comment" [(commentId, "Nice", "bob")]
                   (map (\c => (c.id, c.body, c.author.username)) cs)
        , checkError "authenticate before loading a missing article" 401 (guest.deleteArticlesBySlug "missing")
        , checkError "missing article stops nested lookup" 404 (guest.getCommentsById "missing" commentId)
        , do r <- success (request client Get "/api/articles/missing/comments/invalid")
             check "decode all keys before loading the article" 400 r.code
        ]

checkAccounts : ConduitClient -> ConduitClient -> Registration -> User -> IO ()
checkAccounts guest author aliceData alice =
    runTests
        [ checkError "duplicate registration" 422 (guest.postUsers aliceData)
        , do r <- success (guest.postLogin (MkLogin "a@example.test" "demo"))
             check "login" ("alice", "a@example.test", alice.token) (r.username, r.email, r.token)
        , checkError "current user requires sign-in" 401 guest.getUser
        , checkError "reject another user's email" 422
                (author.putUser (MkUserEdit Nothing (Just "B@example.test") Nothing Nothing Nothing))
        , checkError "feed requires sign-in" 401 (guest.getFeed (MkPagination 20 0))
        , do _ <- success (author.putUser (MkUserEdit Nothing Nothing Nothing (Just (Just "hi")) Nothing))
             r <- success (author.putUser (MkUserEdit Nothing Nothing Nothing Nothing (Just (Just "avatar"))))
             check "omitted field survives edit" (Just "hi", Just "avatar") (r.bio, r.image)
        , do r <- success author.getUser
             check "stored account retains email and token" (alice.email, alice.token) (r.email, r.token)
        , do r <- success (author.putUser (MkUserEdit Nothing Nothing Nothing (Just Nothing) Nothing))
             check "explicit null clears bio" Nothing r.bio
        ]

checkProfiles : ConduitClient -> ConduitClient -> ConduitClient -> String -> IO ()
checkProfiles guest author reader slug =
    runTests
        [ do r <- success (reader.getFeed (MkPagination 20 0))
             check "feed starts empty" (0, 0) (r.articlesCount, length r.articles)
        , checkError "missing profile" 404 (guest.getProfilesByUsername "missing")
        , checkError "cannot follow yourself" 422 (author.postFollow "alice")
        , do p <- success (reader.postFollow "alice")
             check "follow returns the public profile" ("alice", True, Nothing, Just "avatar")
                   (p.username, p.following, p.bio, p.image)
        , do publicView <- success (guest.getProfilesByUsername "alice")
             readerView <- success (reader.getProfilesByUsername "alice")
             check "profile reflects the viewer" (False, True) (publicView.following, readerView.following)
        , do r <- success (reader.getFeed (MkPagination 20 0))
             check "feed includes followed author" (1, [(slug, "alice", True)])
                   (r.articlesCount, map feedSummary r.articles)
        ]

checkArticles : ConduitClient -> ConduitClient -> ConduitClient -> String -> IO ()
checkArticles guest author reader slug =
    runTests
        [ do _ <- success (reader.postFavorite slug)
             r <- success (reader.postFavorite slug)
             check "favorites are idempotent" (True, 1) (r.favorited, r.favoritesCount)
        , do r <- success (guest.getArticles (MkFilters (Just "idris") (Just "alice") (Just "bob") 0 0))
             check "filtered count precedes pagination" (1, 0) (r.articlesCount, length r.articles)
        , do tags <- success guest.getTags
             check "published tags" ["idris"] tags
        , checkError "only author can update article" 403
                     (reader.putArticlesBySlug slug (MkArticleEdit Nothing Nothing (Just "changed") Nothing))
        , checkError "reject blank tag on publish" 422 (author.publish (MkDraft "New" "Intro" "Body" [" "]))
        , checkError "reject blank tag on edit" 422
                (author.putArticlesBySlug slug (MkArticleEdit Nothing Nothing Nothing (Just [" "])))
        , do original <- success (guest.getArticlesBySlug slug)
             check "rejected draft leaves article unchanged" ["idris"] original.tagList
        , do _ <- success (author.putArticlesBySlug slug (MkArticleEdit Nothing Nothing (Just "édité") (Just ["api", "api"])))
             r <- success (guest.getArticlesBySlug slug)
             check "edit preserves omitted fields and deduplicates tags"
                   ("Hello Idris", "Intro", "édité", ["api"]) (r.title, r.description, r.body, r.tagList)
        , do publicView <- success (guest.getArticlesBySlug slug)
             readerView <- success (reader.getArticlesBySlug slug)
             check "edited article resolves favorites for each viewer" (False, True, 1)
                   (publicView.favorited, readerView.favorited, readerView.favoritesCount)
        ]

checkComments : ConduitClient -> ConduitClient -> ConduitClient -> String -> Nat -> IO ()
checkComments guest author reader slug commentId =
    runTests
        [ do other <- success (author.publish (MkDraft "Other" "Intro" "Body" []))
             checkError "comment lookup is scoped to its article" 404 (guest.getCommentsById other.slug commentId)
        , checkError "comment belongs to its own author" 403 (author.deleteCommentsById slug commentId)
        , do let edit = reader.putCommentsById slug commentId
             r <- success (edit (MkMessage "updated"))
             check "edit typed comment ID" (commentId, "updated") (r.id, r.body)
        , do success (reader.deleteCommentsById slug commentId)
             checkError "delete comment" 404 (guest.getCommentsById slug commentId)
        , do cs <- success (guest.getComments slug)
             check "deleted comment leaves an empty list" 0 (length cs)
        ]

exercise : Client -> IO ()
exercise client = do
    checkDocs client
    checkInputs client
    let guest = connectConduit client
    let aliceData = MkRegistration "alice" "a@example.test" "demo"
    alice <- success (guest.postUsers aliceData)
    let Just author = connectConduitAs ("Token " ++ alice.token) client | Nothing => die "Invalid author token"
    bob <- success (guest.postUsers (MkRegistration "bob" "b@example.test" "demo"))
    let Just reader = connectConduitAs ("Token " ++ bob.token) client | Nothing => die "Invalid reader token"
    article <- success (author.publish (MkDraft "Hello Idris" "Intro" "First" ["idris", "idris"]))
    let slug = article.slug
    comment <- success (reader.postComments slug (MkMessage "Nice"))
    checkCreation client guest article comment
    checkAccounts guest author aliceData alice
    checkProfiles guest author reader slug
    checkArticles guest author reader slug
    checkComments guest author reader slug comment.id
    runTests
        [ do p <- success (reader.deleteFollow "alice")
             check "unfollow returns the updated profile" False p.following
        , do success (author.deleteArticlesBySlug slug)
             checkError "delete article" 404 (guest.getArticlesBySlug slug)
        ]

checkStore : IO Bool
checkStore = do
    store <- newStore
    response <- perform (requestFromTarget Get "/" [] "") $ newContext store $ do
        modifyDB { nextId $= S }
        modifyDB { nextId $= S }
        db <- readDB
        pure (ok (show db.nextId))
    check "both writes are visible within one request" "3" response.body

export
conduitTests : IO ()
conduitTests = do
    let spec = openAPI "Conduit" "1.0" endpoints
    let root = requestFromTarget Get "/" [] ""
    runTests
        [ checkStore
        , do r <- perform root (withDocs spec (method Get (pure notFound)))
             check "welcome preserves an explicit root response" 404 r.code
        , do r <- perform root (withDocs spec (method Post (pure noContent)))
             check "welcome preserves a method mismatch" 405 r.code
        ]
    store <- newStore
    exercise (local (\req => perform req (withDocs spec (newContext store Examples.Conduit.Server.api))))

-- Opt in to running the same workflow against a fresh local demo server.
main : IO ()
main = do
    [_, port] <- getArgs | _ => die "Usage: conduit-tests PORT"
    let Just n = the (Maybe Int) (fromParam port) | Nothing => die "Invalid port"
    unless (n > 0 && n <= 65535) (die "Invalid port")
    exercise (http (IPv4Addr 127 0 0 1, n))
