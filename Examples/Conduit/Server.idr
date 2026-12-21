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
    let others = filter ((/= u.id) . UserRow.id) db.users
    when (isBlank u.user.username || isBlank u.user.email || u.accepts "") $ throw (invalid "Required fields cannot be empty")
    when (any (\other => other.user.username == u.user.username) others) $ throw (problem 422 "username" "has already been taken")
    when (any (\other => other.user.email == u.user.email) others) $ throw (problem 422 "email" "has already been taken")
    if fresh then insertUser u else replaceUser u
    pure u.user

membership : Bool -> Nat -> List Nat -> List Nat
membership add key xs = if add then key :: delete key xs else delete key xs

require : Exception Response e => Maybe a -> App e a
require = maybe (throw notFound) pure

findUser : Has [ConduitEffects, Exception Response] e => String -> App e UserRow
findUser name = do
    db <- readDB
    require (byName db name)

setFollowing : Has [Rendering, Context UserRow] e => Bool -> String -> App e Profile
setFollowing add name = do
    target <- findUser name
    when (target.id == me.id) $ throw (invalid "Cannot follow yourself")
    replaceUser ({ follows $= membership add target.id } me)
    pure ({ following := add } (toProfile target))

validateDraft : Exception Response e => Draft -> App e Draft
validateDraft draft = do
    when (any isBlank (draft.title :: draft.description :: draft.body :: draft.tagList)) $
        throw (invalid "Article fields cannot be blank")
    pure ({ tagList $= nub } draft)

slugify : Nat -> String -> String
slugify id title =
    let base = joinBy "-" (words (pack (map clean (unpack (toLower title)))))
    in (if isBlank base then "article" else base) ++ "-" ++ show id
  where
    clean : Char -> Char
    clean c = if isAlphaNum c && ord c < 128 then c else ' '

checkOwner : (Context UserRow e, Exception Response e) => Nat -> App e ()
checkOwner authorId = when (me.id /= authorId) (throw forbidden)

findArticle : Has [ConduitEffects, Exception Response] e => String -> App e ArticleRow
findArticle slug = do
    db <- readDB
    require (find ((== slug) . ArticleRow.slug) db.articles)

findComment : Has [ConduitEffects, Exception Response] e => String -> Nat -> App e (ArticleRow, CommentRow)
findComment slug id = do
    article <- findArticle slug
    comment <- require (find ((== id) . CommentRow.id) article.comments)
    pure (article, comment)

setFavorite : Has [Rendering, Context UserRow] e => Bool -> String -> App e Article
setFavorite add slug = do
    article <- findArticle slug
    let updated = { favorites $= membership add me.id } article
    saveArticle updated
    toArticle updated

getHello : Context Request e => App e String
getHello = pure ("Hello, Http! " ++ (context Request).path)

postUsers : Has [ConduitEffects, Exception Response] e => Registration -> App e User
postUsers (MkRegistration name email password) = do
    id <- nextId <$> readDB
    let user = MkUser (trim name) (toLower (trim email)) Nothing Nothing ("demo-" ++ show id)
    saveUser (MkUserRow id user [] (== password)) True

postLogin : Has [ConduitEffects, Exception Response] e => Login -> App e User
postLogin (MkLogin email password) = do
    db <- readDB
    case find (\u => u.user.email == toLower (trim email) && u.accepts password) db.users of
        Nothing => throw (problem 401 "email or password" "is invalid")
        Just u => pure u.user

getUser : Context UserRow e => App e User
getUser = pure me.user

putUser : Has [ConduitEffects, Context UserRow, Exception Response] e => UserEdit -> App e User
putUser (MkUserEdit name email password bio image) =
    saveUser
        ({ user->username := trim (fromMaybe me.user.username name)
         , user->email := toLower (trim (fromMaybe me.user.email email))
         , accepts := maybe me.accepts (\p => (== p)) password
         , user->bio := fromMaybe me.user.bio bio
         , user->image := fromMaybe me.user.image image
         } me)
        False

getProfilesByUsername : Rendering e => String -> App e Profile
getProfilesByUsername name = toProfile <$> findUser name

postFollow, deleteFollow : Has [Rendering, Context UserRow] e => String -> App e Profile
postFollow = setFollowing True
deleteFollow = setFollowing False

getTags : ConduitEffects e => App e (List String)
getTags = do
    db <- readDB
    pure (nub (concatMap (\a => a.content.tagList) db.articles))

getArticles : Rendering e => Filters -> App e ArticlePage
getArticles (MkFilters tag author fan limit offset) = do
    db <- readDB
    let matches = filter (\a => maybe True (\t => elem t a.content.tagList) tag &&
                         maybe True (\name => map UserRow.id (byName db name) == Just a.authorId) author &&
                         maybe True (\name => maybe False (\u => elem u.id a.favorites) (byName db name)) fan)
                         db.articles
    page limit offset matches

getFeed : Has [Rendering, Context UserRow] e => Pagination -> App e ArticlePage
getFeed (MkPagination limit offset) = do
    db <- readDB
    page limit offset (filter (\a => elem a.authorId me.follows) db.articles)

publish : Has [Rendering, Context UserRow] e => Draft -> App e Article
publish draft = do
    content <- validateDraft draft
    time <- now
    id <- nextId <$> readDB
    let a = MkArticleRow id me.id (slugify id content.title) content time time [] []
    insertArticle a
    toArticle a

getArticlesBySlug : Rendering e => String -> App e Article
getArticlesBySlug slug = findArticle slug >>= toArticle

putArticlesBySlug : Has [Rendering, Context UserRow] e => String -> ArticleEdit -> App e Article
putArticlesBySlug slug (MkArticleEdit title desc body tags) = do
    article <- findArticle slug
    checkOwner article.authorId
    content <- validateDraft
        ({ title := fromMaybe article.content.title title
         , description := fromMaybe article.content.description desc
         , body := fromMaybe article.content.body body
         , tagList := fromMaybe article.content.tagList tags
         } article.content)
    time <- now
    let updated =
            { content := content
            , slug := slugify article.id content.title
            , updatedAt := time
            } article
    saveArticle updated
    toArticle updated

deleteArticlesBySlug : Has [ConduitEffects, Context UserRow, Exception Response] e => String -> App e ()
deleteArticlesBySlug slug = do
    article <- findArticle slug
    checkOwner article.authorId
    removeArticle article

postFavorite, deleteFavorite : Has [Rendering, Context UserRow] e => String -> App e Article
postFavorite = setFavorite True
deleteFavorite = setFavorite False

getComments : Rendering e => String -> App e (List Comment)
getComments slug = do
    article <- findArticle slug
    traverse toComment article.comments

getCommentsById : Rendering e => String -> Nat -> App e Comment
getCommentsById slug id = do
    (_, comment) <- findComment slug id
    toComment comment

postComments : Has [Rendering, Context UserRow] e => String -> Message -> App e Comment
postComments slug (MkMessage body) = do
    article <- findArticle slug
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    id <- nextId <$> readDB
    let c = MkCommentRow id me.id body time time
    insertComment article c
    toComment c

putCommentsById : Has [Rendering, Context UserRow] e => String -> Nat -> Message -> App e Comment
putCommentsById slug id (MkMessage body) = do
    (article, comment) <- findComment slug id
    checkOwner comment.authorId
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    let updated =
            { body := body
            , updatedAt := time
            } comment
    saveArticle ({ comments $= map (\x => if x.id == id then updated else x) } article)
    toComment updated

deleteCommentsById : Has [ConduitEffects, Context UserRow, Exception Response] e => String -> Nat -> App e ()
deleteCommentsById slug id = do
    (article, comment) <- findComment slug id
    checkOwner comment.authorId
    saveArticle ({ comments $= filter ((/= id) . CommentRow.id) } article)

export
api : Has [Routing, ConduitEffects] e => Application e
api = header (allowOrigin "*") $ %runElab bindAPI `{endpoints} {auth = Just `{authenticate}}

main : IO ()
main = do
    store <- newStore
    serial <- synchronized
    devServer "Conduit" endpoints $ serial $ newContext store api
