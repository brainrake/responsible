module Examples.Conduit.Server

import Responsible.API.Derive
import Examples.Conduit.API
import Examples.Conduit.Store
import Data.List
import Data.String

%language ElabReflection

wrap : ToJSON a => String -> a -> JSON
wrap key value = JObject [(key, toJSON value)]

me : Context UserRow e => UserRow
me = context UserRow

problem : Int -> String -> String -> Response
problem code key msg = { code := code } (ok (wrap "errors" (wrap key [msg])))

invalid : String -> Response
invalid = problem 422 "body"

isBlank : String -> Bool
isBlank s = trim s == ""

saveUser : Has [ConduitEffects, Exception Response] e => UserRow -> Bool -> App e User
saveUser u fresh = do
    db <- readDB
    let others = filter ((/= u.uid) . uid) db.users
    when (isBlank u.user.username || isBlank u.user.email || u.accepts "") $ throw (invalid "Required fields cannot be empty")
    when (any (\other => other.user.username == u.user.username) others) $ throw (problem 422 "username" "has already been taken")
    when (any (\other => other.user.email == u.user.email) others) $ throw (problem 422 "email" "has already been taken")
    if fresh then insertUser u else replaceUser u
    pure u.user

membership : Bool -> Nat -> List Nat -> List Nat
membership add key xs = if add then key :: delete key xs else delete key xs

setFollowing : Has [ConduitEffects, Context UserRow, Exception Response] e => Bool -> String -> App e Profile
setFollowing add name = do
    target <- findUser name
    when (target.uid == me.uid) $ throw (invalid "Cannot follow yourself")
    let updated = { follows $= membership add target.uid } me
    replaceUser updated
    newContext (Just updated) $ pure (toProfile target)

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

checkOwner : (Context UserRow e, Exception Response e) => Nat -> App e ()
checkOwner author = when (me.uid /= author) (throw forbidden)

setFavorite : Has [Rendering, Context UserRow] e => Bool -> String -> App e Article
setFavorite add slug = do
    a <- findArticle slug
    let updated = { favorites $= membership add me.uid } a
    saveArticle updated
    toArticle updated

server : ServerSpec
server = Server `{endpoints} `{UserRow} `{ConduitEffects}

%runElab declareAPI server

getHello = pure ("Hello, Http! " ++ (context Request).path)

postUsers (MkRegistration name email password) = do
    id <- nextId <$> readDB
    let user = MkUser (trim name) (toLower (trim email)) Nothing Nothing ("demo-" ++ show id)
    saveUser (MkUserRow id user [] (== password)) True

postLogin (MkLogin email password) = do
    db <- readDB
    case find (\u => u.user.email == toLower (trim email) && u.accepts password) db.users of
        Nothing => throw (problem 401 "email or password" "is invalid")
        Just u => pure u.user

getUser = pure me.user

putUser (MkUserEdit name email password bio image) =
    saveUser
        ({ user->username := trim (fromMaybe me.user.username name)
         , user->email := toLower (trim (fromMaybe me.user.email email))
         , accepts := maybe me.accepts (\p => (== p)) password
         , user->bio := fromMaybe me.user.bio bio
         , user->image := fromMaybe me.user.image image
         } me)
        False

getProfilesByUsername name = toProfile <$> findUser name

postFollow = setFollowing True
deleteFollow = setFollowing False

getTags = do
    db <- readDB
    pure (nub (concatMap (\a => a.content.tagList) db.articles))

getArticles (MkFilters tag author fan limit offset) = do
    db <- readDB
    let matches = filter (\a => maybe True (\t => elem t a.content.tagList) tag &&
                         maybe True (\name => map uid (byName db name) == Just a.author) author &&
                         maybe True (\name => maybe False (\u => elem u.uid a.favorites) (byName db name)) fan)
                         db.articles
    page limit offset matches

getFeed (limit, offset) = do
    db <- readDB
    page limit offset (filter (\a => elem a.author me.follows) db.articles)

publish draft = do
    content <- validateDraft draft
    time <- now
    id <- nextId <$> readDB
    let a = MkArticleRow id me.uid (slugify id content.title) content time time [] []
    insertArticle a
    toArticle a

getArticlesBySlug slug = findArticle slug >>= toArticle

putArticlesBySlug (slug, MkArticleEdit title desc body tags) = do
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
    toArticle updated

deleteArticlesBySlug slug = do
    a <- findArticle slug
    checkOwner a.author
    removeArticle a

postFavorite = setFavorite True
deleteFavorite = setFavorite False

getComments slug = do
    a <- findArticle slug
    traverse toComment a.comments

getCommentsById (slug, id) = do
    a <- findArticle slug
    c <- findComment a id
    toComment c

postComments (slug, MkMessage body) = do
    a <- findArticle slug
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    id <- nextId <$> readDB
    let c = MkCommentRow id me.uid body time time
    insertComment a c
    toComment c

putCommentsById (slug, (id, MkMessage body)) = do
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
    toComment updated

deleteCommentsById (slug, id) = do
    a <- findArticle slug
    c <- findComment a id
    checkOwner c.author
    saveArticle ({ comments $= filter ((/= id) . cid) } a)

%runElab exportAPI "dispatch" server

export
api : Has [Routing, ConduitEffects] e => Application e
api = do
    user <- authenticate
    header (allowOrigin "*") $ dispatch user

main : IO ()
main = do
    store <- newStore
    run $ listen "127.0.0.1:8000" (newContext store api)
