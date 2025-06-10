module BackendTask.Extra exposing (combine)

import BackendTask exposing (BackendTask)


type Tree a
    = Node (Tree a) (Tree a)
    | Leaf a


combine : List (BackendTask error a) -> BackendTask error (List a)
combine list =
    case list of
        [] ->
            BackendTask.succeed []

        head :: tail ->
            let
                len =
                    List.length list
            in
            combineHelp (len // 2) head tail
                |> BackendTask.map toList


toList : Tree a -> List a
toList node =
    let
        go : List (Tree a) -> List a -> List a
        go queue acc =
            case queue of
                [] ->
                    acc

                head :: tail ->
                    case head of
                        Leaf v ->
                            go tail (v :: acc)

                        Node l r ->
                            go (r :: l :: tail) acc
    in
    go [ node ] []


combineHelp : Int -> BackendTask error a -> List (BackendTask error a) -> BackendTask error (Tree a)
combineHelp halfLength head tail =
    let
        ( left, right ) =
            splitAt halfLength tail

        go : BackendTask error a -> List (BackendTask error a) -> BackendTask error (Tree a)
        go h t =
            case t of
                [] ->
                    BackendTask.map Leaf h

                _ ->
                    combineHelp (halfLength // 2) h t
    in
    case right of
        [] ->
            go head left

        rh :: rt ->
            go head left
                |> BackendTask.andThen (\lr -> BackendTask.map (Node lr) (go rh rt))


splitAt : Int -> List a -> ( List a, List a )
splitAt count list =
    let
        go i before after =
            if i <= 0 then
                ( List.reverse before, after )

            else
                case after of
                    [] ->
                        ( List.reverse before, after )

                    h :: t ->
                        go (i - 1) (h :: before) t
    in
    go count [] list
