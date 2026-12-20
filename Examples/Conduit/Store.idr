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
0 ConduitEffects : List Error -> Type
ConduitEffects = Has [Context Store, CanIO]

export
readDB : ConduitEffects e => App e Database
readDB = let Memory ref = context Store in primIO (readIORef ref)

export
modifyDB : ConduitEffects e => (Database -> Database) -> App e ()
modifyDB update = let Memory ref = context Store in primIO (modifyIORef ref update)

viewer : Context (Maybe User) e => Maybe User
viewer = context (Maybe User)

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

export
now : CanIO e => App e String
now = timestamp <$> primIO (clockTime UTC)

-- Demo only: predictable local tokens and an in-memory equality check, not secure auth.
export
authenticate : Has [ConduitEffects, Context Request] e => App e (Maybe User)
authenticate = case lookupHeader "Authorization" (context Request).headers of
    Nothing => pure Nothing
    Just credential => do
        db <- readDB
        pure (find (\u => credential == "Token " ++ u.info.token) db.users)

export
insertUser : ConduitEffects e => User -> App e ()
insertUser u = modifyDB
    { nextId $= S
    , users $= (u ::)
    }

export
replaceUser : ConduitEffects e => User -> App e ()
replaceUser u = modifyDB { users $= map (\old => if old.uid == u.uid then u else old) }

export
insertArticle : ConduitEffects e => Article -> App e ()
insertArticle a = modifyDB
    { nextId $= S
    , articles $= (a ::)
    }

replaceArticle : Article -> Database -> Database
replaceArticle updated = { articles $= map (\a => if a.aid == updated.aid then updated else a) }

export
saveArticle : ConduitEffects e => Article -> App e ()
saveArticle = modifyDB . replaceArticle

export
removeArticle : ConduitEffects e => Article -> App e ()
removeArticle a = modifyDB { articles $= filter ((/= a.aid) . Article.aid) }

export
insertComment : ConduitEffects e => Article -> Comment -> App e ()
insertComment a c = modifyDB ({ nextId $= S } . replaceArticle ({ comments $= (c ::) } a))

export
byName : Database -> String -> Maybe User
byName db name = find (\u => u.info.username == name) db.users

export
require : Exception Response e => Maybe a -> App e a
require = maybe (throw notFound) pure

export
findUser : Has [ConduitEffects, Exception Response] e => String -> App e User
findUser name = do
    db <- readDB
    require (byName db name)

export
findArticle : Has [ConduitEffects, Exception Response] e => String -> App e Article
findArticle slug = do
    db <- readDB
    require (find ((== slug) . Article.slug) db.articles)

export
findComment : Exception Response e => Article -> Nat -> App e Comment
findComment a id = require (find ((== id) . cid) a.comments)

export
userProfile : Context (Maybe User) e => User -> Profile
userProfile u = MkProfile u.info.username u.info.bio u.info.image (maybe False (elem u.uid . follows) viewer)

public export
0 Rendering : List Error -> Type
Rendering = Has [ConduitEffects, Context (Maybe User), Exception Response]

authorProfile : Rendering e => Nat -> App e Profile
authorProfile uid = do
    db <- readDB
    case find ((== uid) . User.uid) db.users of
        Nothing => throw serverError
        Just u => pure (userProfile u)

export
commentInfo : Rendering e => Comment -> App e CommentInfo
commentInfo c = do
    author <- authorProfile c.author
    pure (MkCommentInfo c.cid c.body c.createdAt c.updatedAt author)

export
articleInfo : Rendering e => Article -> App e ArticleInfo
articleInfo a = do
    author <- authorProfile a.author
    let favorited = maybe False (\u => elem u.uid a.favorites) viewer
    let Publish title desc body tags = a.content
    pure (MkArticleInfo a.slug title desc body tags a.createdAt a.updatedAt
                        favorited (length a.favorites) author)

export
page : Rendering e => Nat -> Nat -> List Article -> App e ArticlePage
page limit offset matches = do
    articles <- traverse articleInfo (take limit (drop offset matches))
    pure (MkArticlePage articles (length matches))
