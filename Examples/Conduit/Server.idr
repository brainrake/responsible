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

target : Context ProfileRow e => ProfileRow
target = context ProfileRow

setFollowing : Has [ConduitEffects, Context UserRow, Context ProfileRow, Exception Response] e => Bool -> App e Profile
setFollowing add = do
    when (target.userId == me.uid) $ throw (invalid "Cannot follow yourself")
    replaceUser ({ follows $= membership add target.userId } me)
    pure ({ following := add } target.profile)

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

article : Context ArticleRow e => ArticleRow
article = context ArticleRow

comment : Context CommentRow e => CommentRow
comment = context CommentRow

setFavorite : Has [Rendering, Context UserRow, Context ArticleRow] e => Bool -> App e Article
setFavorite add = do
    let updated = { favorites $= membership add me.uid } article
    saveArticle updated
    toArticle updated

server : ServerSpec
server = Server `{endpoints} `{UserRow} `{ConduitEffects}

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

getProfilesByUsername : Context ProfileRow e => App e Profile
getProfilesByUsername = pure target.profile

postFollow, deleteFollow :
    Has [ConduitEffects, Context UserRow, Context ProfileRow, Exception Response] e => App e Profile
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
                         maybe True (\name => map uid (byName db name) == Just a.author) author &&
                         maybe True (\name => maybe False (\u => elem u.uid a.favorites) (byName db name)) fan)
                         db.articles
    page limit offset matches

getFeed : Has [Rendering, Context UserRow] e => Pagination -> App e ArticlePage
getFeed (MkPagination limit offset) = do
    db <- readDB
    page limit offset (filter (\a => elem a.author me.follows) db.articles)

publish : Has [Rendering, Context UserRow] e => Draft -> App e Article
publish draft = do
    content <- validateDraft draft
    time <- now
    id <- nextId <$> readDB
    let a = MkArticleRow id me.uid (slugify id content.title) content time time [] []
    insertArticle a
    toArticle a

getArticlesBySlug : Has [Rendering, Context ArticleRow] e => App e Article
getArticlesBySlug = toArticle article

putArticlesBySlug : Has [Rendering, Context UserRow, Context ArticleRow] e => ArticleEdit -> App e Article
putArticlesBySlug (MkArticleEdit title desc body tags) = do
    checkOwner article.author
    content <- validateDraft
        ({ title := fromMaybe article.content.title title
         , description := fromMaybe article.content.description desc
         , body := fromMaybe article.content.body body
         , tagList := fromMaybe article.content.tagList tags
         } article.content)
    time <- now
    let updated =
            { content := content
            , slug := slugify article.aid content.title
            , updatedAt := time
            } article
    saveArticle updated
    toArticle updated

deleteArticlesBySlug :
    Has [ConduitEffects, Context UserRow, Context ArticleRow, Exception Response] e => App e ()
deleteArticlesBySlug = do
    checkOwner article.author
    removeArticle article

postFavorite, deleteFavorite : Has [Rendering, Context UserRow, Context ArticleRow] e => App e Article
postFavorite = setFavorite True
deleteFavorite = setFavorite False

getComments : Has [Rendering, Context ArticleRow] e => App e (List Comment)
getComments = traverse toComment article.comments

getCommentsById : Has [Rendering, Context CommentRow] e => App e Comment
getCommentsById = toComment comment

postComments : Has [Rendering, Context UserRow, Context ArticleRow] e => Message -> App e Comment
postComments (MkMessage body) = do
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    id <- nextId <$> readDB
    let c = MkCommentRow id me.uid body time time
    insertComment article c
    toComment c

putCommentsById :
    Has [Rendering, Context UserRow, Context ArticleRow, Context CommentRow] e => Message -> App e Comment
putCommentsById (MkMessage body) = do
    checkOwner comment.author
    when (isBlank body) $ throw (invalid "Comment cannot be blank")
    time <- now
    let updated =
            { body := body
            , updatedAt := time
            } comment
    saveArticle ({ comments $= map (\x => if x.cid == comment.cid then updated else x) } article)
    toComment updated

deleteCommentsById :
    Has [ConduitEffects, Context UserRow, Context ArticleRow, Context CommentRow, Exception Response] e => App e ()
deleteCommentsById = do
    checkOwner comment.author
    saveArticle ({ comments $= filter ((/= comment.cid) . cid) } article)

%runElab exportAPI "dispatch" server

export
api : Has [Routing, ConduitEffects] e => Application e
api = do
    user <- authenticate
    header (allowOrigin "*") $ dispatch user

main : IO ()
main = do
    store <- newStore
    devServer "Conduit" endpoints (newContext store api)
