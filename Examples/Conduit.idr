module Examples.Conduit

import Http
import Control.App.Http.Derive
import Examples.ConduitAPI
import Data.IORef
import Data.List
import Data.String
import System.Clock

%language ElabReflection

record User where
    constructor MkUser
    uid : Nat
    username, email : String
    bio, image : Maybe String
    follows : List Nat
    token : String
    accepts : String -> Bool

record Comment where
    constructor MkComment
    cid, author : Nat
    body, createdAt, updatedAt : String

record Article where
    constructor MkArticle
    aid, author : Nat
    slug, title, description, body : String
    tags : List String
    createdAt, updatedAt : String
    favorites : List Nat
    comments : List Comment

record Database where
    constructor DB
    nextId : Nat
    users : List User
    articles : List Article

export
data Store = Memory (IORef Database)

export
newStore : IO Store
newStore = Memory <$> newIORef (DB 1 [] [])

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

wrap : ToJSON a => String -> a -> JSON
wrap key value = JObject [(key, toJSON value)]

userInfo : User -> UserInfo
userInfo u = MkUserInfo u.username u.email u.bio u.image u.token

record View where
    constructor Viewing
    store : IORef Database
    db : Database
    viewer : Maybe User
    now : String

0 Needs : List Error -> Type
Needs e = Has [Context View, Context Request, PrimIO, Exception Response] e

view : Context View e => View
view = context View

me : Context User e => User
me = context User

userProfile : View -> User -> Profile
userProfile v u = MkProfile u.username u.bio u.image (maybe False (elem u.uid . follows) v.viewer)

authorProfile : Exception Response e => View -> Nat -> App e Profile
authorProfile v uid = case find ((== uid) . User.uid) v.db.users of
    Nothing => throw serverError
    Just u => pure (userProfile v u)

commentInfo : Exception Response e => View -> Comment -> App e CommentInfo
commentInfo v c = do
    author <- authorProfile v c.author
    pure (MkCommentInfo c.cid c.body c.createdAt c.updatedAt author)

articleInfo : Exception Response e => View -> Article -> App e ArticleInfo
articleInfo v a = do
    author <- authorProfile v a.author
    let favorited = maybe False (\u => elem u.uid a.favorites) v.viewer
    pure (MkArticleInfo a.slug a.title a.description a.body a.tags a.createdAt a.updatedAt
                        favorited (length a.favorites) author)

problem : Int -> String -> String -> Response
problem code key msg = { code := code } (ok (wrap "errors" (wrap key [msg])))

invalid : String -> Response
invalid = problem 422 "body"

isBlank : String -> Bool
isBlank s = trim s == ""

-- Demo only: predictable local tokens and an in-memory equality check, not secure auth.
authenticate : Request -> Database -> Maybe User
authenticate req db = do
    credential <- lookupHeader "Authorization" req.headers
    find (\u => credential == "Token " ++ u.token) db.users

save : PrimIO e => View -> Database -> App e ()
save v db = primIO (writeIORef v.store db)

replaceUser : Database -> User -> Database
replaceUser db u =
    { users $= map (\old => if old.uid == u.uid then u else old) } db

saveUser : Needs e => View -> User -> Bool -> App e UserInfo
saveUser v u fresh = do
    let others = filter ((/= u.uid) . uid) v.db.users
    when (isBlank u.username || isBlank u.email || u.accepts "") $ throw (invalid "Required fields cannot be empty")
    when (any ((== u.username) . User.username) others) $ throw (problem 422 "username" "has already been taken")
    when (any ((== u.email) . User.email) others) $ throw (problem 422 "email" "has already been taken")
    save v (if fresh
        then { nextId $= S
             , users := u :: others
             } v.db
        else replaceUser v.db u)
    pure (userInfo u)

membership : Bool -> Nat -> List Nat -> List Nat
membership add key xs = if add then key :: delete key xs else delete key xs

byName : Database -> String -> Maybe User
byName db name = find ((== name) . User.username) db.users

require : Exception Response e => Maybe a -> App e a
require = maybe (throw notFound) pure

setFollowing : (Needs e, Context User e) => Bool -> String -> App e Profile
setFollowing add name = do
    target <- require (byName view.db name)
    when (target.uid == me.uid) $ throw (invalid "Cannot follow yourself")
    let updated = { follows $= membership add target.uid } me
    save view (replaceUser view.db updated)
    pure (userProfile ({ viewer := Just updated } view) target)

slugify : Nat -> String -> String
slugify aid title =
    let base = joinBy "-" (words (pack (map clean (unpack (toLower title)))))
    in (if isBlank base then "article" else base) ++ "-" ++ show aid
  where
    clean : Char -> Char
    clean c = if isAlphaNum c && ord c < 128 then c else ' '

saveArticle : PrimIO e => View -> Article -> App e ()
saveArticle v updated =
    save v
        ({ articles $= map (\a => if a.aid == updated.aid then updated else a) } v.db)

findArticle : Exception Response e => View -> String -> App e Article
findArticle v slug = require (find ((== slug) . Article.slug) v.db.articles)

findComment : Exception Response e => Article -> Nat -> App e Comment
findComment a id = require (find ((== id) . cid) a.comments)

checkOwner : (Context User e, Exception Response e) => Nat -> App e ()
checkOwner author = when (me.uid /= author) (throw forbidden)

setFavorite : (Needs e, Context User e) => Bool -> String -> App e ArticleInfo
setFavorite add slug = do
    a <- findArticle view slug
    let updated = { favorites $= membership add me.uid } a
    saveArticle view updated
    articleInfo view updated

page : Exception Response e => View -> Nat -> Nat -> List Article -> App e ArticlePage
page v limit offset matches = do
    articles <- traverse (articleInfo v) (take limit (drop offset matches))
    pure (MkArticlePage articles (length matches))

namespace Handlers
    %runElab declareHandlers `{contract} `{User} `{Needs}

    hello = pure ("Hello, Http! " ++ (context Request).path)

    register (Register name email password) =
        saveUser view (MkUser view.db.nextId (trim name) (toLower (trim email)) Nothing Nothing []
                         ("demo-" ++ show view.db.nextId) (== password)) True

    login (SignIn email password) =
        case find (\u => u.email == toLower (trim email) && u.accepts password) view.db.users of
            Nothing => throw (problem 401 "email or password" "is invalid")
            Just u => pure (userInfo u)

    currentUser = pure (userInfo me)

    editUser (EditUser name email password bio image) =
        saveUser view
            ({ username := trim (fromMaybe me.username name)
             , email := toLower (trim (fromMaybe me.email email))
             , accepts := maybe me.accepts (\p => (== p)) password
             , bio := fromMaybe me.bio bio
             , image := fromMaybe me.image image
             } me)
            False

    profile name = userProfile view <$> require (byName view.db name)

    follow = setFollowing True
    unfollow = setFollowing False
    legacyProfile = Handlers.profile
    legacyFollow = setFollowing True
    legacyUnfollow = setFollowing False

    tags = pure (nub (concatMap Article.tags view.db.articles))

    listArticles (FilterBy tag author fan limit offset) = do
        let matches = filter (\a => maybe True (\t => elem t a.tags) tag &&
                             maybe True (\name => map uid (byName view.db name) == Just a.author) author &&
                             maybe True (\name => maybe False (\u => elem u.uid a.favorites) (byName view.db name)) fan)
                             view.db.articles
        page view limit offset matches

    feed (limit, offset) =
        page view limit offset (filter (\a => elem a.author me.follows) view.db.articles)

    publish (Publish title desc body tags) = do
        when (any isBlank (title :: desc :: body :: tags)) $ throw (invalid "Article fields cannot be blank")
        let a = MkArticle view.db.nextId me.uid (slugify view.db.nextId title) title desc body (nub tags) view.now view.now [] []
        save view
            ({ nextId $= S
             , articles $= (a ::)
             } view.db)
        articleInfo view a

    article slug = findArticle view slug >>= articleInfo view

    editArticle (slug, EditArticle title desc body tags) = do
        a <- findArticle view slug
        checkOwner a.author
        let name = fromMaybe a.title title
        let updated =
                { title := name
                , slug := slugify a.aid name
                , description := fromMaybe a.description desc
                , body := fromMaybe a.body body
                , tags := nub (fromMaybe a.tags tags)
                , updatedAt := view.now
                } a
        when (any isBlank (updated.title :: updated.description :: updated.body :: updated.tags)) $
            throw (invalid "Article fields cannot be blank")
        saveArticle view updated
        articleInfo view updated

    deleteArticle slug = do
        a <- findArticle view slug
        checkOwner a.author
        save view ({ articles $= filter ((/= slug) . Article.slug) } view.db)

    favorite = setFavorite True
    unfavorite = setFavorite False

    comments slug = do
        a <- findArticle view slug
        traverse (commentInfo view) a.comments

    comment (slug, id) = do
        a <- findArticle view slug
        c <- findComment a id
        commentInfo view c

    addComment (slug, Say body) = do
        a <- findArticle view slug
        when (isBlank body) $ throw (invalid "Comment cannot be blank")
        let c = MkComment view.db.nextId me.uid body view.now view.now
        saveArticle
            ({ db->nextId $= S } view)
            ({ comments $= (c ::) } a)
        commentInfo view c

    editComment (slug, (id, Say body)) = do
        a <- findArticle view slug
        c <- findComment a id
        checkOwner c.author
        when (isBlank body) $ throw (invalid "Comment cannot be blank")
        let updated =
                { body := body
                , updatedAt := view.now
                } c
        saveArticle view
            ({ comments $= map (\x => if x.cid == id then updated else x) } a)
        commentInfo view updated

    deleteComment (slug, id) = do
        a <- findArticle view slug
        c <- findComment a id
        checkOwner c.author
        saveArticle view ({ comments $= filter ((/= id) . cid) } a)

    export
    dispatch : Needs e => Has [State Route String, Exception NoRoute] e => Maybe User -> Api e
    dispatch viewer = serve viewer (%runElab bindAPI `{contract})

export
api : Has [Context Request, State Route String, Exception NoRoute, HasErr AppHasIO, Context Store] e => Api e
api = do
    Memory ref <- getContext Store
    db <- primIO (readIORef ref)
    req <- getRequest
    now <- primIO (clockTime UTC)
    let v = Viewing ref db (authenticate req db) (timestamp now)
    header (allowOrigin "*") $
        Control.App.handle (the (Api (Response :: e)) (newContext v (dispatch v.viewer))) pure pure

main : IO ()
main = do
    store <- newStore
    run $ devServer "127.0.0.1:8000" (newContext store api)
