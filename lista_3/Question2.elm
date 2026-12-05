module Question2 exposing (..)


type Peg
    = A
    | B
    | C


type alias Point =
    ( Float, Float )


type alias Triangle =
    { a : Point, b : Point, c : Point }


hanoi : Int -> Peg -> Peg -> Peg -> List ( Int, Peg, Peg )
hanoi n from to via =
    if n <= 0 then
        []

    else
        hanoi (n - 1) from via to
            ++ [ ( n, from, to ) ]
            ++ hanoi (n - 1) via to from


diskMoved : Int -> Int
diskMoved k =
    if k <= 0 then
        0

    else
        countTrailingZeros k 0


countTrailingZeros : Int -> Int -> Int
countTrailingZeros value zeros =
    if modBy 2 value == 1 then
        zeros + 1

    else
        countTrailingZeros (value // 2) (zeros + 1)


sierpinski : Int -> Triangle -> List Triangle
sierpinski n triangle =
    if n <= 0 then
        [ triangle ]

    else
        let
            midpoint ( x1, y1 ) ( x2, y2 ) =
                ( (x1 + x2) / 2, (y1 + y2) / 2 )

            ab =
                midpoint triangle.a triangle.b

            ac =
                midpoint triangle.a triangle.c

            bc =
                midpoint triangle.b triangle.c

            corners =
                [ { a = triangle.a, b = ab, c = ac }
                , { a = ab, b = triangle.b, c = bc }
                , { a = ac, b = bc, c = triangle.c }
                ]
        in
        List.concatMap (sierpinski (n - 1)) corners


-- resolução da questão 9c42
