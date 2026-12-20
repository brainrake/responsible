module Examples.Conduit.API

import Http
import Control.App.Http.Derive
import public Examples.Conduit.Model

%language ElabReflection

public export
pagination : Input (Arg (Nat, Nat))
pagination = imap (\p => (p.limit, p.offset)) (uncurry PageBy) queryFields

-- Keep literal segments local so clients still infer ordinary strings.
fromString : String -> Input Skip
fromString = s

public export
profiles : String -> String -> String -> String -> API
profiles path view follow unfollow =
    let profile = wrappedOutput Profile "profile" 200 in
    under (s path </> str "username")
        [ GET view blank profile
        , authenticated
            [POST follow "follow" profile
            , DELETE unfollow "follow" profile] ]

public export
contract : API
contract =
    let user = wrappedOutput UserInfo "user"
        article = wrappedOutput ArticleInfo "article"
        comment = wrappedOutput CommentInfo "comment"
        page = jsonOutput ArticlePage 200 in
    group "api"
    [ GET "hello" "hello" (textOutput 200)
    , group "users"
        [ POST "register" (jsonInput Registration) (user 201)
        , POST "login" ("login" </> jsonInput Login) (user 200) ]
    , authenticated
        [ GET "currentUser" "user" (user 200)
        , PUT "editUser" ("user" </> jsonInput UserEdit) (user 200) ]
    , profiles "profiles" "profile" "follow" "unfollow"
    , profiles "profile" "legacyProfile" "legacyFollow" "legacyUnfollow"
    , GET "tags" "tags" (wrappedOutput (List String) "tags" 200)
    , group "articles"
        [ GET "listArticles" (query Filters) page
        , authenticated
            [ POST "publish" (jsonInput Draft) (article 201)
            , GET "feed" ("feed" </> pagination) page ]
        , under (str "slug")
            [ GET "article" blank (article 200)
            , authenticated
                [ PUT "editArticle" (jsonInput ArticleEdit) (article 200)
                , DELETE "deleteArticle" blank (emptyAt 204)
                , POST "favorite" "favorite" (article 200)
                , DELETE "unfavorite" "favorite" (article 200) ]
            , group "comments"
                [ GET "comments" blank (wrappedOutput (List CommentInfo) "comments" 200)
                , authenticated [POST "addComment" (jsonInput Message) (comment 201)]
                , under (nat "id")
                    [ GET "comment" blank (comment 200)
                    , authenticated
                        [ PUT "editComment" (jsonInput Message) (comment 200)
                        , DELETE "deleteComment" blank (emptyAt 204) ] ] ] ] ] ]

%runElab deriveAPI "Conduit" `{contract}

export
asUser : String -> Client -> ConduitClient
asUser token = connectConduit . withHeader ("Authorization", "Token " ++ token)
