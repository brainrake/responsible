module Examples.Conduit.Server

import Responsible.API.Derive
import Examples.Conduit.API
import Examples.Conduit.Store
import Data.List
import Data.String

%language ElabReflection

wrap : ToJSON a => String -> a -> JSON
wrap key value = JObject [(key, toJSON value)]

me : Context User e => User
me = context User

problem : Int -> String -> String -> Response
problem code key msg = { code := code } (ok (wrap "errors" (wrap key [msg])))

invalid : String -> Response
invalid = problem 422 "body"

isBlank : String -> Bool
isBlank s = trim s == ""

saveUser : Has [ConduitEffects, Exception Response] e => User -> Bool -> App e UserInfo
saveUser u fresh = do
    let others = filter ((/= u.uid) . uid) db.users
    when (isBlank u.info.username || isBlank u.info.email || u.accepts "") $ throw (invalid "Required fields cannot be empty")
    when (any (\other => other.info.username == u.info.username) others) $ throw (problem 422 "username" "has already been taken")
    when (any (\other => other.info.email == u.info.email) others) $ throw (problem 422 "email" "has already been taken")
    if fresh then insertUser u else replaceUser u
    pure u.info

membership : Bool -> Nat -> List Nat -> List Nat
membership add key xs = if add then key :: delete key xs else delete key xs

setFollowing : Has [ConduitEffects, Context User, Exception Response] e => Bool -> String -> App e Profile
setFollowing add name = do
    target <- require (byName name)
    when (target.uid == me.uid) $ throw (invalid "Cannot follow yourself")
    let updated = { follows $= membership add target.uid } me
    replaceUser updated
    newContext (Just updated) $ pure (userProfile target)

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

setFavorite : Has [ConduitEffects, Context User, Context (Maybe User), Exception Response] e =>
              Bool -> String -> App e ArticleInfo
setFavorite add slug = do
    a <- findArticle slug
    let updated = { favorites $= membership add me.uid } a
    saveArticle updated
    articleInfo updated

server : ServerSpec
server = Server `{endpoints} `{User} `{ConduitEffects}

%runElab declareAPI server

hello = pure ("Hello, Http! " ++ (context Request).path)

register (Register name email password) = do
    let id = db.nextId
    let info = MkUserInfo (trim name) (toLower (trim email)) Nothing Nothing ("demo-" ++ show id)
    saveUser (MkUser id info [] (== password)) True

login (SignIn email password) =
    case find (\u => u.info.email == toLower (trim email) && u.accepts password) db.users of
        Nothing => throw (problem 401 "email or password" "is invalid")
        Just u => pure u.info

currentUser = pure me.info

editUser (EditUser name email password bio image) =
    saveUser
        ({ info->username := trim (fromMaybe me.info.username name)
         , info->email := toLower (trim (fromMaybe me.info.email email))
         , accepts := maybe me.accepts (\p => (== p)) password
         , info->bio := fromMaybe me.info.bio bio
         , info->image := fromMaybe me.info.image image
         } me)
        False

profile name = userProfile <$> require (byName name)

follow = setFollowing True
unfollow = setFollowing False

tags = pure (nub (concatMap (\a => a.content.tagList) db.articles))

listArticles (FilterBy tag author fan limit offset) = do
    let matches = filter (\a => maybe True (\t => elem t a.content.tagList) tag &&
                         maybe True (\name => map uid (byName name) == Just a.author) author &&
                         maybe True (\name => maybe False (\u => elem u.uid a.favorites) (byName name)) fan)
                         db.articles
    page limit offset matches

feed (limit, offset) =
    page limit offset (filter (\a => elem a.author me.follows) db.articles)

publish draft = do
    content <- validateDraft draft
    time <- now
    let id = db.nextId
    let a = MkArticle id me.uid (slugify id content.title) content time time [] []
    insertArticle a
    articleInfo a

article slug = findArticle slug >>= articleInfo

editArticle (slug, EditArticle title desc body tags) = do
    a <- findArticle slug
    checkOwner a.author
    content <- validateDraft
        ({ title := fromMaybe a.content.title title
         , description := fromMaybe a.content.description desc
         , body := fromMaybe a.content.body body
         , tagList := fromMaybe a.content.tagList tags
         } a.content)
    time <- now
    let updated =
            { content := content
            , slug := slugify a.aid content.title
            , updatedAt := time
            } a
    saveArticle updated
    articleInfo updated

deleteArticle slug = do
    a <- findArticle slug
    checkOwner a.author
    removeArticle a

favorite = setFavorite True
unfavorite = setFavorite False

comments slug = do
    a <- findArticle slug
    traverse commentInfo a.comments

comment (slug, id) = do
    a <- findArticle slug
    c <- findComment a id
    commentInfo c

addComment (slug, Say body) = do
    a <- findArticle slug
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    let c = MkComment db.nextId me.uid body time time
    insertComment a c
    commentInfo c

editComment (slug, (id, Say body)) = do
    a <- findArticle slug
    c <- findComment a id
    checkOwner c.author
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    let updated =
            { body := body
            , updatedAt := time
            } c
    saveArticle ({ comments $= map (\x => if x.cid == id then updated else x) } a)
    commentInfo updated

deleteComment (slug, id) = do
    a <- findArticle slug
    c <- findComment a id
    checkOwner c.author
    saveArticle ({ comments $= filter ((/= id) . cid) } a)

%runElab exportAPI "dispatch" server

export
api : Has [Routing, CanIO, Context Store] e => Application e
api = do
    database <- snapshot
    let user = authenticate (context Request) database
    header (allowOrigin "*") $ newContext database $ dispatch user

main : IO ()
main = do
    store <- newStore
    run $ listen "127.0.0.1:8000" (newContext store api)
