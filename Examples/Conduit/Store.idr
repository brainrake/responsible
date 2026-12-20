module Examples.Conduit.Store

import Network.HTTP.Server
import Examples.Conduit.API
import Data.IORef
import Data.List
import System.Clock

public export
record UserRow where
    constructor MkUserRow
    uid : Nat
    user : User
    follows : List Nat
    accepts : String -> Bool

public export
record ProfileRow where
    constructor MkProfileRow
    userId : Nat
    profile : Profile

public export
record CommentRow where
    constructor MkCommentRow
    cid, author : Nat
    body, createdAt, updatedAt : String

public export
record ArticleRow where
    constructor MkArticleRow
    aid, author : Nat
    slug : String
    content : Draft
    createdAt, updatedAt : String
    favorites : List Nat
    comments : List CommentRow

public export
record Database where
    constructor MkDatabase
    nextId : Nat
    users : List UserRow
    articles : List ArticleRow

export
data Store = MkStore (IORef Database)

||| Create an empty, independent Conduit store.
export
newStore : IO Store
newStore = MkStore <$> newIORef (MkDatabase 1 [] [])

public export
0 ConduitEffects : List Error -> Type
ConduitEffects = Has [Context Store, CanIO]

export
readDB : ConduitEffects e => App e Database
readDB = let MkStore ref = context Store in primIO (readIORef ref)

export
modifyDB : ConduitEffects e => (Database -> Database) -> App e ()
modifyDB update = let MkStore ref = context Store in primIO (modifyIORef ref update)

viewer : Context (Maybe UserRow) e => Maybe UserRow
viewer = context (Maybe UserRow)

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
authenticate : Has [ConduitEffects, Context Request] e => App e (Maybe UserRow)
authenticate = case lookupHeader "Authorization" (context Request).headers of
    Nothing => pure Nothing
    Just credential => do
        db <- readDB
        pure (find (\u => credential == "Token " ++ u.user.token) db.users)

export
insertUser : ConduitEffects e => UserRow -> App e ()
insertUser u = modifyDB
    { nextId $= S
    , users $= (u ::)
    }

export
replaceUser : ConduitEffects e => UserRow -> App e ()
replaceUser u = modifyDB { users $= map (\old => if old.uid == u.uid then u else old) }

export
insertArticle : ConduitEffects e => ArticleRow -> App e ()
insertArticle a = modifyDB
    { nextId $= S
    , articles $= (a ::)
    }

replaceArticle : ArticleRow -> Database -> Database
replaceArticle updated = { articles $= map (\a => if a.aid == updated.aid then updated else a) }

export
saveArticle : ConduitEffects e => ArticleRow -> App e ()
saveArticle = modifyDB . replaceArticle

export
removeArticle : ConduitEffects e => ArticleRow -> App e ()
removeArticle a = modifyDB { articles $= filter ((/= a.aid) . ArticleRow.aid) }

export
insertComment : ConduitEffects e => ArticleRow -> CommentRow -> App e ()
insertComment a c = modifyDB ({ nextId $= S } . replaceArticle ({ comments $= (c ::) } a))

export
byName : Database -> String -> Maybe UserRow
byName db name = find (\u => u.user.username == name) db.users

export
require : Exception Response e => Maybe a -> App e a
require = maybe (throw notFound) pure

export
loadArticlesBySlug : Has [ConduitEffects, Exception Response] e => String -> App e ArticleRow
loadArticlesBySlug slug = do
    db <- readDB
    require (find ((== slug) . ArticleRow.slug) db.articles)

export
loadCommentsById : (Context ArticleRow e, Exception Response e) => Nat -> App e CommentRow
loadCommentsById id = require (find ((== id) . cid) (context ArticleRow).comments)

toProfile : Context (Maybe UserRow) e => UserRow -> Profile
toProfile u = MkProfile u.user.username u.user.bio u.user.image (maybe False (elem u.uid . follows) viewer)

public export
0 Rendering : List Error -> Type
Rendering = Has [ConduitEffects, Context (Maybe UserRow), Exception Response]

export
loadProfilesByUsername : Rendering e => String -> App e ProfileRow
loadProfilesByUsername name = do
    db <- readDB
    u <- require (byName db name)
    pure (MkProfileRow u.uid (toProfile u))

authorProfile : Rendering e => Nat -> App e Profile
authorProfile uid = do
    db <- readDB
    case find ((== uid) . UserRow.uid) db.users of
        Nothing => throw serverError
        Just u => pure (toProfile u)

export
toComment : Rendering e => CommentRow -> App e Comment
toComment c = do
    author <- authorProfile c.author
    pure (MkComment c.cid c.body c.createdAt c.updatedAt author)

export
toArticle : Rendering e => ArticleRow -> App e Article
toArticle a = do
    author <- authorProfile a.author
    let favorited = maybe False (\u => elem u.uid a.favorites) viewer
    let MkDraft title desc body tags = a.content
    pure (MkArticle a.slug title desc body tags a.createdAt a.updatedAt
                    favorited (length a.favorites) author)

export
page : Rendering e => Nat -> Nat -> List ArticleRow -> App e ArticlePage
page limit offset matches = do
    articles <- traverse toArticle (take limit (drop offset matches))
    pure (MkArticlePage articles (length matches))
