module Examples.Conduit.API

import Responsible
import Responsible.API.Literals

%language ElabReflection

public export
record Registration where
    constructor Register
    username, email, password : String

public export
record Login where
    constructor SignIn
    email, password : String

public export
record UserEdit where
    constructor EditUser
    username, email, password : Maybe String
    bio, image : Maybe (Maybe String)

public export
record Draft where
    constructor Publish
    title, description, body : String
    tagList : List String

public export
record ArticleEdit where
    constructor EditArticle
    title, description, body : Maybe String
    tagList : Maybe (List String)

public export
record Message where
    constructor Say
    body : String

-- Only these public views cross the wire; the store and login predicates stay private.
public export
record UserInfo where
    constructor MkUserInfo
    username, email : String
    bio, image : Maybe String
    token : String

public export
record Profile where
    constructor MkProfile
    username : String
    bio, image : Maybe String
    following : Bool

public export
record CommentInfo where
    constructor MkCommentInfo
    id : Nat
    body, createdAt, updatedAt : String
    author : Profile

public export
record ArticleInfo where
    constructor MkArticleInfo
    slug, title, description, body : String
    tagList : List String
    createdAt, updatedAt : String
    favorited : Bool
    favoritesCount : Nat
    author : Profile

public export
record ArticlePage where
    constructor MkArticlePage
    articles : List ArticleInfo
    articlesCount : Nat

public export
record Filters where
    constructor FilterBy
    tag, author, favorited : Maybe String
    limit, offset : Nat

public export
record Pagination where
    constructor PageBy
    limit, offset : Nat

%runElab do
    for_ [`{Filters}, `{Pagination}] (deriveQueryWith
        [ ("limit", `(20))
        , ("offset", `(0))
        ])
    for_ [`{Registration}, `{Login}] (deriveJSONWith [Wrapped "user"])
    deriveJSONWith [Wrapped "user", OmitNothing] `{UserEdit}
    deriveJSONWith [Wrapped "article", DefaultFor "tagList" `([])] `{Draft}
    deriveJSONWith [Wrapped "article", OmitNothing] `{ArticleEdit}
    deriveJSONWith [Wrapped "comment"] `{Message}
    for_ [`{UserInfo}, `{Profile}, `{CommentInfo}, `{ArticleInfo}, `{ArticlePage}] deriveJSON

public export
pagination : Input (Arg (Nat, Nat))
pagination = imap (\p => (p.limit, p.offset)) (uncurry PageBy) queryFields

public export
endpoints : API
endpoints =
    let user = wrapped UserInfo "user"
        profile = wrapped Profile "profile" 200
        article = wrapped ArticleInfo "article"
        comment = wrapped CommentInfo "comment"
        page = json ArticlePage 200 in
    "api" </>
    [ "hello" </> GET "hello" (text 200)
    , "users" </>
        [ jsonBody Registration </> POST "register" (user 201)
        , "login" </> jsonBody Login </> POST "login" (user 200) ]
    , "user" </> authenticated
        [ GET "currentUser" (user 200)
        , jsonBody UserEdit </> PUT "editUser" (user 200) ]
    , "profiles" </> str "username" </>
        [ GET "profile" profile
        , "follow" </> authenticated
            [ POST "follow" profile
            , DELETE "unfollow" profile ] ]
    , "tags" </> GET "tags" (wrapped (List String) "tags" 200)
    , "articles" </>
        [ query Filters </> GET "listArticles" page
        , authenticated
            [ jsonBody Draft </> POST "publish" (article 201)
            , "feed" </> pagination </> GET "feed" page ]
        , str "slug" </>
            [ GET "article" (article 200)
            , authenticated
                [ jsonBody ArticleEdit </> PUT "editArticle" (article 200)
                , DELETE "deleteArticle" (empty 204)
                , "favorite" </>
                    [ POST "favorite" (article 200)
                    , DELETE "unfavorite" (article 200) ] ]
            , "comments" </>
                [ GET "comments" (wrapped (List CommentInfo) "comments" 200)
                , authenticated [jsonBody Message </> POST "addComment" (comment 201)]
                , nat "id" </>
                    [ GET "comment" (comment 200)
                    , authenticated
                        [ jsonBody Message </> PUT "editComment" (comment 200)
                        , DELETE "deleteComment" (empty 204) ] ] ] ] ] ]

%runElab deriveClient "Conduit" `{endpoints}

export
asUser : String -> Client -> ConduitClient
asUser token = connectConduit . withHeader ("Authorization", "Token " ++ token)
