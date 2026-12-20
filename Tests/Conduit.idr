module Tests.Conduit

import Responsible
import Responsible.Test
import Data.List
import Examples.Conduit.API
import Examples.Conduit.Server
import Examples.Conduit.Store
import System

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

checkArticleWire : Client -> String -> IO Bool
checkArticleWire client slug = do
    r <- success (request client Get ("/api/articles/" ++ urlEncode slug))
    let Right json = the (Either ClientError JSON) (expectJSON r) | Left err => die (show err)
    article <- the (IO JSON) (value json ["article"])
    profile <- the (IO JSON) (value article ["author"])
    let JObject fields = profile | _ => die "Expected article.author to be an object"
    check "wire: article wrapper and public author profile only"
          (200, slug, the String "alice", False, ["bio", "following", "image", "username"])
          (r.code, !(value article ["slug"]), !(value profile ["username"]),
           !(value profile ["following"]), sort (map fst fields))

feedSummary : Article -> (String, String, Bool)
feedSummary a = (a.slug, a.author.username, a.author.following)

exercise : Client -> IO ()
exercise client = do
    let guest = connectConduit client
    let aliceData = MkRegistration "alice" "a@example.test" "demo"
    alice <- success (guest.register aliceData)
    let author = asUser alice.token client
    bob <- success (guest.register (MkRegistration "bob" "b@example.test" "demo"))
    let reader = asUser bob.token client
    article <- success (author.publish (MkDraft "Hello Idris" "Intro" "First" ["idris", "idris"]))
    let slug = article.slug
    comment <- success (reader.addComment (slug, MkMessage "Nice"))
    let cid = comment.id
    let spec = openAPI "Conduit" "1.0" endpoints
    articleProps <- responseProperties spec "/api/articles/{slug}"
    tagsProps <- responseProperties spec "/api/tags"
    draftSchema <- the (IO JSON) (value spec ["paths", "/api/articles", "post", "requestBody", "content",
                                             "application/json", "schema", "properties", "article"])
    runTests
        [ check "generated GET hello" "Hello, Http! /api/hello" !(success guest.hello)
        , check "literal path takes no argument" "/api/articles/feed?limit=10&offset=0"
                (url (named endpoints "feed") (10, 0))
        , check "derived filters omit absent fields" "/api/articles?tag=a%2Bb&limit=5&offset=2"
                (url (named endpoints "listArticles") (MkFilters (Just "a+b") Nothing Nothing 5 2))
        , do let Right (MkFilters tag author fan limit offset, []) =
                    (query Filters).read [] (requestFromTarget Get "/api/articles?author=alice" [] "")
                    | _ => die "Failed to decode article filters"
             check "derived pagination defaults" (Nothing, Just "alice", Nothing, 20, 0) (tag, author, fan, limit, offset)
        , do r <- success (request client Get "/api/articles?limit=oops")
             check "invalid limit is not a default" 400 r.code
        , do r <- success (request client Get "/api/articles?tag=a&tag=b")
             check "repeated optional query field" 400 r.code
        , check "creation uses one timestamp per item" (article.createdAt, comment.createdAt)
                (article.updatedAt, comment.updatedAt)
        , check "published article" ("Hello Idris", ["idris"], "alice")
                (article.title, article.tagList, article.author.username)
        , checkArticleWire client slug
        , do r <- success (guest.comment (slug, cid))
             check "Conduit: create users, article and comment" ("Nice", "bob") (r.body, r.author.username)
        , do cs <- success (guest.comments slug)
             check "comments include the reader's comment" [(cid, "Nice", "bob")]
                   (map (\c => (c.id, c.body, c.author.username)) cs)
        , do [tag, _, _, limit, offset] <- the (IO (List JSON)) (value spec ["paths", "/api/articles", "get", "parameters"])
                 | _ => die "Expected five query parameters"
             check "OpenAPI query names, optionality and numeric defaults"
                   (the String "tag", False, the String "limit", False, the Nat 20, the Nat 0)
                   (!(value tag ["name"]), !(value tag ["required"]), !(value limit ["name"]), !(value limit ["required"]),
                    !(value limit ["schema", "default"]), !(value offset ["schema", "default"]))
        , do JObject follow <- the (IO JSON) (value spec ["paths", "/api/profiles/{username}/follow", "post"])
                 | _ => die "Expected a follow operation"
             check "bodyless POST omits OpenAPI requestBody" False (elem "requestBody" (map fst follow))
        , check "OpenAPI comment operation" (the String "editComment")
                !(value spec ["paths", "/api/articles/{slug}/comments/{id}", "put", "operationId"])
        , check "OpenAPI article author username" (the String "string")
                !(value articleProps ["article", "properties", "author", "properties", "username", "type"])
        , checkStringArray "OpenAPI article tagList" !(value articleProps ["article", "properties", "tagList"])
        , checkStringArray "OpenAPI tags" !(value tagsProps ["tags"])
        , check "OpenAPI required draft fields" (the (List String) ["title", "description", "body"])
                !(value draftSchema ["required"])
        , check "OpenAPI draft tag default" (the (List String) [])
                !(value draftSchema ["properties", "tagList", "default"])
        , do let Right draft = the (Either DecodeError Draft) (decodeJSON #"{"article":{"title":"A","description":"B","body":"C"}}"#)
                 | Left err => die (show err)
             check "missing tagList defaults to empty" [] draft.tagList
        , do let Left err = the (Either DecodeError Draft) (decodeJSON #"{"article":{"title":"A","description":"B","body":"C","tagList":[42]}}"#)
                 | Right _ => die "Invalid tag was accepted"
             check "derived errors retain the nested field and index" "article: tagList: 0: Expected string" (show err)
        , check "patch omission and explicit null on the wire" #"{"user":{"bio":null}}"#
                (show (toJSON (MkUserEdit Nothing Nothing Nothing (Just Nothing) Nothing)))
        , check "named comment URL" "/api/articles/hello%20world/comments/42"
                (url (named endpoints "comment") ("hello world", 42))
        , checkError "duplicate registration" 422 (guest.register aliceData)
        , do r <- success (guest.login (MkLogin "a@example.test" "demo"))
             check "login" ("alice", "a@example.test", alice.token) (r.username, r.email, r.token)
        , checkError "current user requires sign-in" 401 guest.currentUser
        , checkError "reject another user's email" 422
                (author.editUser (MkUserEdit Nothing (Just "B@example.test") Nothing Nothing Nothing))
        , checkError "feed requires sign-in" 401 (guest.feed (20, 0))
        , do _ <- success (author.editUser (MkUserEdit Nothing Nothing Nothing (Just (Just "hi")) Nothing))
             r <- success (author.editUser (MkUserEdit Nothing Nothing Nothing Nothing (Just (Just "avatar"))))
             check "omitted field survives edit" (Just "hi", Just "avatar") (r.bio, r.image)
        , do r <- success author.currentUser
             check "stored account retains email and token" (alice.email, alice.token) (r.email, r.token)
        , do r <- success (author.editUser (MkUserEdit Nothing Nothing Nothing (Just Nothing) Nothing))
             check "explicit null clears bio" Nothing r.bio
        , do r <- success (reader.feed (20, 0))
             check "feed starts empty" (0, 0) (r.articlesCount, length r.articles)
        , check "profile URL" "/api/profiles/alice" (url (named endpoints "profile") "alice")
        , do p <- success (reader.follow "alice")
             check "follow returns the public profile" ("alice", True, Nothing, Just "avatar")
                   (p.username, p.following, p.bio, p.image)
        , do r <- success (reader.feed (20, 0))
             check "feed includes followed author" (1, [(slug, "alice", True)])
                   (r.articlesCount, map feedSummary r.articles)
        , do _ <- success (reader.favorite slug)
             r <- success (reader.favorite slug)
             check "favorites are idempotent" (True, 1) (r.favorited, r.favoritesCount)
        , do r <- success (guest.listArticles (MkFilters (Just "idris") (Just "alice") (Just "bob") 0 0))
             check "filtered count precedes pagination" (1, 0) (r.articlesCount, length r.articles)
        , do tags <- success guest.tags
             check "published tags" ["idris"] tags
        , checkError "only author can update article" 403
                     (reader.editArticle (slug, MkArticleEdit Nothing Nothing (Just "changed") Nothing))
        , checkError "reject blank tag on publish" 422 (author.publish (MkDraft "New" "Intro" "Body" [" "]))
        , checkError "reject blank tag on edit" 422
                (author.editArticle (slug, MkArticleEdit Nothing Nothing Nothing (Just [" "])))
        , do original <- success (guest.article slug)
             check "rejected draft leaves article unchanged" ["idris"] original.tagList
        , do _ <- success (author.editArticle (slug, MkArticleEdit Nothing Nothing (Just "édité") (Just ["api", "api"])))
             r <- success (guest.article slug)
             check "edit preserves omitted fields and deduplicates tags"
                   ("Hello Idris", "Intro", "édité", ["api"]) (r.title, r.description, r.body, r.tagList)
        , do publicView <- success (guest.article slug)
             readerView <- success (reader.article slug)
             check "edited article resolves favorites for each viewer" (False, True, 1)
                   (publicView.favorited, readerView.favorited, readerView.favoritesCount)
        , checkError "comment belongs to its own author" 403 (author.deleteComment (slug, cid))
        , do r <- success (reader.editComment (slug, (cid, MkMessage "updated")))
             check "edit typed comment ID" (cid, "updated") (r.id, r.body)
        , do success (reader.deleteComment (slug, cid))
             checkError "delete comment" 404 (guest.comment (slug, cid))
        , do cs <- success (guest.comments slug)
             check "deleted comment leaves an empty list" 0 (length cs)
        , do p <- success (reader.unfollow "alice")
             check "unfollow returns the updated profile" False p.following
        , do success (author.deleteArticle slug)
             checkError "delete article" 404 (guest.article slug)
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
    runTests [checkStore]
    store <- newStore
    exercise (local (\req => perform req (newContext store Examples.Conduit.Server.api)))

-- Opt in to running the same workflow against a fresh local demo server.
main : IO ()
main = do
    [_, port] <- getArgs | _ => die "Usage: conduit-tests PORT"
    let Just n = the (Maybe Int) (fromParam port) | Nothing => die "Invalid port"
    unless (n > 0 && n <= 65535) (die "Invalid port")
    exercise (http (IPv4Addr 127 0 0 1, n))
