module Question12 exposing (..)


type Tree
    = Leaf
    | Node Tree Tree


size : Tree -> Int
size tree =
    case tree of
        Leaf ->
            0

        Node left right ->
            1 + size left + size right


allTrees : Int -> List Tree
allTrees n =
    if n < 0 then
        []

    else if n == 0 then
        [ Leaf ]

    else
        List.range 0 (n - 1)
            |> List.concatMap
                (\leftSize ->
                    let
                        leftTrees =
                            allTrees leftSize

                        rightTrees =
                            allTrees (n - 1 - leftSize)
                    in
                    List.concatMap
                        (\left ->
                            List.map (\right -> Node left right) rightTrees
                        )
                        leftTrees
                )


toParens : Tree -> String
toParens tree =
    case tree of
        Leaf ->
            ""

        Node left right ->
            "(" ++ toParens left ++ ")" ++ toParens right


catalan : Int -> Int
catalan n =
    if n < 0 then
        0

    else
        List.range 1 n
            |> List.foldl
                (\_ values ->
                    let
                        next =
                            List.map2 (*) values (List.reverse values)
                                |> List.sum
                    in
                    values ++ [ next ]
                )
                [ 1 ]
            |> List.reverse
            |> List.head
            |> Maybe.withDefault 1
