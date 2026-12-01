module Question10 exposing (..)


countCollisions : Int -> Int
countCollisions n =
    let
        mass =
            toFloat 100 ^ toFloat n
    in
    simulate 0 (-1) mass 0


simulate : Float -> Float -> Float -> Int -> Int
simulate vSmall vLarge mass collisions =
    if vLarge < vSmall then
        let
            nextSmall =
                ((1 - mass) * vSmall + 2 * mass * vLarge) / (1 + mass)

            nextLarge =
                ((mass - 1) * vLarge + 2 * vSmall) / (1 + mass)
        in
        simulate nextSmall nextLarge mass (collisions + 1)

    else if vSmall < 0 then
        simulate -vSmall vLarge mass (collisions + 1)

    else
        collisions
