module Question8 exposing (..)


stern : Int -> Int
stern n =
    if n == 0 then
        0

    else if n == 1 then
        1

    else if modBy 2 n == 0 then
        stern (n // 2)

    else
        stern (n // 2) + stern ((n // 2) + 1)


rationals : Int -> List ( Int, Int )
rationals n =
    if n <= 0 then
        []

    else
        List.range 1 n
            |> List.map (\index -> ( stern index, stern (index + 1) ))


gcd : Int -> Int -> Int
gcd a b =
    if b == 0 then
        a

    else
        gcd b (modBy b a)


position : ( Int, Int ) -> Int
position ( p, q ) =
    if p == q then
        1

    else if p < q then
        2 * position ( p, q - p )

    else
        2 * position ( p - q, q ) + 1
