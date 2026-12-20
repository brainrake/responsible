module Examples.Conduit.Model

import Data.Http.DeriveJSON
import Data.Http.DeriveQuery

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
