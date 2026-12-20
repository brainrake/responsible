module Examples.Conduit.Store

import Network.HTTP.Server
import Examples.Conduit.Model
import Data.IORef
import Data.List
import System.Clock

public export
record User where
    constructor MkUser
    uid : Nat
    info : UserInfo
    follows : List Nat
    accepts : String -> Bool

public export
record Comment where
    constructor MkComment
    cid, author : Nat
    body, createdAt, updatedAt : String

public export
record Article where
    constructor MkArticle
    aid, author : Nat
    slug : String
    content : Draft
    createdAt, updatedAt : String
    favorites : List Nat
    comments : List Comment

public export
record Database where
    constructor DB
    nextId : Nat
    users : List User
    articles : List Article

export
data Store = Memory (IORef Database)

||| Create an empty, independent Conduit store.
export
newStore : IO Store
newStore = Memory <$> newIORef (DB 1 [] [])

public export
record View where
    constructor Viewing
    store : Store
    db : Database
    viewer : Maybe User
    now : String

-- UTC from Unix time, using the March-based Gregorian civil_from_days algorithm.
timestamp : Clock UTC -> String
timestamp clock =
    let t = seconds clock
        days = t `div` 86400 + 719468
        era = days `div` 146097
        d = days `mod` 146097
        y = (d - d `div` 1460 + d `div` 36524 - d `div` 146096) `div` 365
        doy = d - (365 * y + y `div` 4 - y `div` 100)
        m = (5 * doy + 2) `div` 153
        day = doy - (153 * m + 2) `div` 5 + 1
        month = if m < 10 then m + 3 else m - 9
        year = era * 400 + y + (if month < 3 then 1 else 0)
    in show year ++ "-" ++ pad 2 month ++ "-" ++ pad 2 day ++ "T" ++
       pad 2 (t `div` 3600 `mod` 24) ++ ":" ++ pad 2 (t `div` 60 `mod` 60) ++ ":" ++
       pad 2 (t `mod` 60) ++ "." ++ pad 3 (nanoseconds clock `div` 1000000) ++ "Z"
  where
    pad : Nat -> Integer -> String
    pad n x = pack (replicate (n `minus` length (show x)) '0') ++ show x

-- Demo only: predictable local tokens and an in-memory equality check, not secure auth.
authenticate : Request -> Database -> Maybe User
authenticate req db = do
    credential <- lookupHeader "Authorization" req.headers
    find (\u => credential == "Token " ++ u.info.token) db.users

||| Read the database, viewer and timestamp once per request.
export
loadView : Has [CanIO, Context Store, Context Request] e => App e View
loadView = do
    let store@(Memory ref) = context Store
    db <- primIO (readIORef ref)
    now <- primIO (clockTime UTC)
    pure (Viewing store db (authenticate (context Request) db) (timestamp now))

save : CanIO e => View -> Database -> App e ()
save v db = let Memory ref = v.store in primIO (writeIORef ref db)

export
insertUser : CanIO e => View -> User -> App e ()
insertUser v u = save v
    ({ nextId $= S
     , users $= (u ::)
     } v.db)

export
replaceUser : CanIO e => View -> User -> App e ()
replaceUser v u = save v
    ({ users $= map (\old => if old.uid == u.uid then u else old) } v.db)

export
insertArticle : CanIO e => View -> Article -> App e ()
insertArticle v a = save v
    ({ nextId $= S
     , articles $= (a ::)
     } v.db)

export
saveArticle : CanIO e => View -> Article -> App e ()
saveArticle v updated =
    save v
        ({ articles $= map (\a => if a.aid == updated.aid then updated else a) } v.db)

export
removeArticle : CanIO e => View -> Article -> App e ()
removeArticle v a = save v ({ articles $= filter ((/= a.aid) . Article.aid) } v.db)

export
insertComment : CanIO e => View -> Article -> Comment -> App e ()
insertComment v a c = saveArticle
    ({ db->nextId $= S } v)
    ({ comments $= (c ::) } a)

export
byName : Database -> String -> Maybe User
byName db name = find (\u => u.info.username == name) db.users

export
require : Exception Response e => Maybe a -> App e a
require = maybe (throw notFound) pure

export
findArticle : Exception Response e => View -> String -> App e Article
findArticle v slug = require (find ((== slug) . Article.slug) v.db.articles)

export
findComment : Exception Response e => Article -> Nat -> App e Comment
findComment a id = require (find ((== id) . cid) a.comments)

export
userProfile : View -> User -> Profile
userProfile v u = MkProfile u.info.username u.info.bio u.info.image (maybe False (elem u.uid . follows) v.viewer)

authorProfile : Exception Response e => View -> Nat -> App e Profile
authorProfile v uid = case find ((== uid) . User.uid) v.db.users of
    Nothing => throw serverError
    Just u => pure (userProfile v u)

export
commentInfo : Exception Response e => View -> Comment -> App e CommentInfo
commentInfo v c = do
    author <- authorProfile v c.author
    pure (MkCommentInfo c.cid c.body c.createdAt c.updatedAt author)

export
articleInfo : Exception Response e => View -> Article -> App e ArticleInfo
articleInfo v a = do
    author <- authorProfile v a.author
    let favorited = maybe False (\u => elem u.uid a.favorites) v.viewer
    let Publish title desc body tags = a.content
    pure (MkArticleInfo a.slug title desc body tags a.createdAt a.updatedAt
                        favorited (length a.favorites) author)

export
page : Exception Response e => View -> Nat -> Nat -> List Article -> App e ArticlePage
page v limit offset matches = do
    articles <- traverse (articleInfo v) (take limit (drop offset matches))
    pure (MkArticlePage articles (length matches))
