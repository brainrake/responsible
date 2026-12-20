module Examples.Conduit.API

import Responsible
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
pagination : Input (Arg (Nat, Nat))
pagination = imap (\p => (p.limit, p.offset)) (uncurry MkPagination) queryFields

public export
endpoints : API
endpoints =
    let user = wrapped User "user"
        profile = wrapped Profile "profile" 200
        article = wrapped Article "article"
        comment = wrapped Comment "comment"
        page = json ArticlePage 200 in
    "api" </>
    [ "hello" </> GET "hello" (text 200)
    , "users" </>
        [ POST "register" Registration (user 201)
        , "login" </> POST "login" Login (user 200) ]
    , "user" </> authenticated
        [ GET "currentUser" (user 200)
        , PUT "editUser" UserEdit (user 200) ]
    , "profiles" </> str "username" </>
        [ GET "profile" profile
        , "follow" </> authenticated
            [ POST "follow" () profile
            , DELETE "unfollow" profile ] ]
    , "tags" </> GET "tags" (wrapped (List String) "tags" 200)
    , "articles" </>
        [ query Filters </> GET "listArticles" page
        , authenticated
            [ POST "publish" Draft (article 201)
            , "feed" </> pagination </> GET "feed" page ]
        , str "slug" </>
            [ GET "article" (article 200)
            , authenticated
                [ PUT "editArticle" ArticleEdit (article 200)
                , DELETE "deleteArticle" (empty 204)
                , "favorite" </>
                    [ POST "favorite" () (article 200)
                    , DELETE "unfavorite" (article 200) ] ]
            , "comments" </>
                [ GET "comments" (wrapped (List Comment) "comments" 200)
                , authenticated [POST "addComment" Message (comment 201)]
                , nat "id" </>
                    [ GET "comment" (comment 200)
                    , authenticated
                        [ PUT "editComment" Message (comment 200)
                        , DELETE "deleteComment" (empty 204) ] ] ] ] ] ]

%runElab deriveClient "Conduit" `{endpoints}

export
asUser : String -> Client -> ConduitClient
asUser token = connectConduit . withHeader ("Authorization", "Token " ++ token)
