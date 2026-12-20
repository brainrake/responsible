module Examples.Conduit.Server

import Http
import Control.App.Http.Derive
import Examples.Conduit.API
import Examples.Conduit.Store
import Data.List
import Data.String

%language ElabReflection

wrap : ToJSON a => String -> a -> JSON
wrap key value = JObject [(key, toJSON value)]

0 Needs : List Error -> Type
Needs e = Has [Context View, Context Request, CanIO, Exception Response] e

view : Context View e => View
view = context View

me : Context User e => User
me = context User

problem : Int -> String -> String -> Response
problem code key msg = { code := code } (ok (wrap "errors" (wrap key [msg])))

invalid : String -> Response
invalid = problem 422 "body"

isBlank : String -> Bool
isBlank s = trim s == ""

saveUser : Needs e => View -> User -> Bool -> App e UserInfo
saveUser v u fresh = do
    let others = filter ((/= u.uid) . uid) v.db.users
    when (isBlank u.info.username || isBlank u.info.email || u.accepts "") $ throw (invalid "Required fields cannot be empty")
    when (any (\other => other.info.username == u.info.username) others) $ throw (problem 422 "username" "has already been taken")
    when (any (\other => other.info.email == u.info.email) others) $ throw (problem 422 "email" "has already been taken")
    if fresh then insertUser v u else replaceUser v u
    pure u.info

membership : Bool -> Nat -> List Nat -> List Nat
membership add key xs = if add then key :: delete key xs else delete key xs

setFollowing : (Needs e, Context User e) => Bool -> String -> App e Profile
setFollowing add name = do
    target <- require (byName view.db name)
    when (target.uid == me.uid) $ throw (invalid "Cannot follow yourself")
    let updated = { follows $= membership add target.uid } me
    replaceUser view updated
    pure (userProfile ({ viewer := Just updated } view) target)

validateDraft : Exception Response e => Draft -> App e Draft
validateDraft draft = do
    when (any isBlank (draft.title :: draft.description :: draft.body :: draft.tagList)) $
        throw (invalid "Article fields cannot be blank")
    pure ({ tagList $= nub } draft)

slugify : Nat -> String -> String
slugify aid title =
    let base = joinBy "-" (words (pack (map clean (unpack (toLower title)))))
    in (if isBlank base then "article" else base) ++ "-" ++ show aid
  where
    clean : Char -> Char
    clean c = if isAlphaNum c && ord c < 128 then c else ' '

checkOwner : (Context User e, Exception Response e) => Nat -> App e ()
checkOwner author = when (me.uid /= author) (throw forbidden)

setFavorite : (Needs e, Context User e) => Bool -> String -> App e ArticleInfo
setFavorite add slug = do
    a <- findArticle view slug
    let updated = { favorites $= membership add me.uid } a
    saveArticle view updated
    articleInfo view updated

server : ServerSpec
server = Handlers `{contract} `{User} `{Needs}

%runElab declareAPI server

hello = pure ("Hello, Http! " ++ (context Request).path)

register (Register name email password) = do
    let id = view.db.nextId
    let info = MkUserInfo (trim name) (toLower (trim email)) Nothing Nothing ("demo-" ++ show id)
    saveUser view (MkUser id info [] (== password)) True

login (SignIn email password) =
    case find (\u => u.info.email == toLower (trim email) && u.accepts password) view.db.users of
        Nothing => throw (problem 401 "email or password" "is invalid")
        Just u => pure u.info

currentUser = pure me.info

editUser (EditUser name email password bio image) =
    saveUser view
        ({ info->username := trim (fromMaybe me.info.username name)
         , info->email := toLower (trim (fromMaybe me.info.email email))
         , accepts := maybe me.accepts (\p => (== p)) password
         , info->bio := fromMaybe me.info.bio bio
         , info->image := fromMaybe me.info.image image
         } me)
        False

profile name = userProfile view <$> require (byName view.db name)

follow = setFollowing True
unfollow = setFollowing False
legacyProfile = Server.profile
legacyFollow = setFollowing True
legacyUnfollow = setFollowing False

tags = pure (nub (concatMap (\a => a.content.tagList) view.db.articles))

listArticles (FilterBy tag author fan limit offset) = do
    let matches = filter (\a => maybe True (\t => elem t a.content.tagList) tag &&
                         maybe True (\name => map uid (byName view.db name) == Just a.author) author &&
                         maybe True (\name => maybe False (\u => elem u.uid a.favorites) (byName view.db name)) fan)
                         view.db.articles
    page view limit offset matches

feed (limit, offset) =
    page view limit offset (filter (\a => elem a.author me.follows) view.db.articles)

publish draft = do
    content <- validateDraft draft
    let id = view.db.nextId
    let a = MkArticle id me.uid (slugify id content.title) content view.now view.now [] []
    insertArticle view a
    articleInfo view a

article slug = findArticle view slug >>= articleInfo view

editArticle (slug, EditArticle title desc body tags) = do
    a <- findArticle view slug
    checkOwner a.author
    content <- validateDraft
        ({ title := fromMaybe a.content.title title
         , description := fromMaybe a.content.description desc
         , body := fromMaybe a.content.body body
         , tagList := fromMaybe a.content.tagList tags
         } a.content)
    let updated =
            { content := content
            , slug := slugify a.aid content.title
            , updatedAt := view.now
            } a
    saveArticle view updated
    articleInfo view updated

deleteArticle slug = do
    a <- findArticle view slug
    checkOwner a.author
    removeArticle view a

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
    insertComment view a c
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

%runElab exportAPI "dispatch" server

export
api : Has [Routing, CanIO, Context Store] e => Api e
api = do
    v <- loadView
    header (allowOrigin "*") $ respond $ newContext v $ dispatch v.viewer

main : IO ()
main = do
    store <- newStore
    run $ devServer "127.0.0.1:8000" (newContext store api)
