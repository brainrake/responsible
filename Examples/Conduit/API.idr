module Examples.Conduit.API

import Responsible
import public Responsible.API.Do
import Responsible.API.Literals

%language ElabReflection

public export
record Registration where
    constructor MkRegistration
    username, email, password : String

public export
record Login where
    constructor MkLogin
    email, password : String

public export
record UserEdit where
    constructor MkUserEdit
    username, email, password : Maybe String
    bio, image : Maybe (Maybe String)

public export
record Draft where
    constructor MkDraft
    title, description, body : String
    tagList : List String

public export
record ArticleEdit where
    constructor MkArticleEdit
    title, description, body : Maybe String
    tagList : Maybe (List String)

public export
record Message where
    constructor MkMessage
    body : String

-- Only these public views cross the wire; the store and login predicates stay private.
public export
record User where
    constructor MkUser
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
record Comment where
    constructor MkComment
    id : Nat
    body, createdAt, updatedAt : String
    author : Profile

public export
record Article where
    constructor MkArticle
    slug, title, description, body : String
    tagList : List String
    createdAt, updatedAt : String
    favorited : Bool
    favoritesCount : Nat
    author : Profile

public export
record ArticlePage where
    constructor MkArticlePage
    articles : List Article
    articlesCount : Nat

public export
record Filters where
    constructor MkFilters
    tag, author, favorited : Maybe String
    limit, offset : Nat

public export
record Pagination where
    constructor MkPagination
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
    for_ [`{API.User}, `{Profile}, `{Comment}, `{Article}, `{ArticlePage}] deriveJSON

public export
endpoints : API
endpoints =
    let token = ApiKey "Authorization"
        user = wrapped User "user"
        profile = wrapped Profile "profile"
        article = wrapped Article "article"
        comment = wrapped Comment "comment"
        page = json ArticlePage in
    "api" </> do
        "hello" </> GET text
        "users" </> do
            POST Registration user
            "login" </> POST {status = 200} Login user
        authenticated token $ "user" </> do
            GET user
            PUT UserEdit user
        "profiles" </> str "username" </> do
            GET profile
            authenticated token $ "follow" </> do
                POST () profile
                DELETE profile
        "tags" </> GET (wrapped (List String) "tags")
        "articles" </> do
            query Filters </> GET page
            authenticated token $ do
                POST {name = "publish"} Draft article
                "feed" </> query Pagination </> GET page
            str "slug" </> do
                GET article
                authenticated token $ do
                    PUT ArticleEdit article
                    DELETE noContent
                    "favorite" </> do
                        POST () article
                        DELETE article
                "comments" </> do
                    GET (wrapped (List Comment) "comments")
                    authenticated token $ POST Message comment
                    nat "id" </> do
                        GET comment
                        authenticated token $ do
                            PUT Message comment
                            DELETE noContent
