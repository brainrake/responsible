module Examples.Model

import Language.Reflection

%language ElabReflection


data Id t = 
    MkId String


Row : Type -> Type
Row t = 
    (Id t, t)


Time : Type
Time = Int
    


record User where
    constructor MkUser
    id : Id User
    email, token, username, bio, image : String


record Article where
    constructor MkArticle
    id : Id Article
    slug, title, description, body : String
    createdAt, updatedAt : Time
    author : Id User


record Comment where
    constructor MkComment
    id : Id Comment
    createdAt, updatedAt : Time
    body : String
    author : Id User


record Favorite where
    constructor MkFavorite
    id : Id Favorite
    user : Id User
    article : Id Article


record Tag where
    constructor MkTag
    id : Id Tag
    article : Id Article
    tag : String


-- %runElab derive "User" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson]
-- %runElab derive "Profile" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson ]
-- %runElab derive "Article" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson ]
-- %runElab derive "Comment" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson ]
-- %runElab derive "Favorite" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson ]
-- %runElab derive "Tag" [Generic, Meta, Eq, Ord, DecEq, Show, ToJson, FromJson ]


interface Db item a where
    get : Id item -> Db item a -> Maybe item
    insert : Row item -> Db item a -> Db item a
    update : Id item -> (Maybe item -> Maybe item) -> Db item a -> Db item a
    remove : Id item -> Db item a -> Db item a


Db item (List (Row item)) where
    get id xs =
        map snd $ head $ filter (\(id_, item) => id == id_) $ xs
    insert (id, item) xs =
        (id, item) :: remove id xs
    update id f xs =
        case f $ get id of
            Just item =>
                insert (id, item) xs
            Nothing => 
                remove id xs
    remove id xs =
        filter (fst . (/= id)) xs


users : List (Row User)
users = [
    (MkId "1", MkUser (MkId "1") "admin@a.aa" "" "admin" "" "" )
    , (MkId "2", MkUser (MkId "2") "tester@a.aa" "" "tester" "" "" )
]
