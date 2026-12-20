module Examples.Conduit.API

import Responsible.API.Derive
import Responsible.API.Literals
import public Examples.Conduit.Model

%language ElabReflection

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
