module Question9 exposing (..)


leibniz : Int -> Float
leibniz n =
    4
        * (List.range 0 (n - 1)
            |> List.map
                (\index ->
                    let
                        sign =
                            if modBy 2 index == 0 then
                                1

                            else
                                -1
                    in
                    toFloat sign / toFloat (2 * index + 1)
                )
            |> List.sum
          )


basel : Int -> Float
basel n =
    List.range 1 n
        |> List.map
            (\index ->
                let
                    value =
                        toFloat index
                in
                1 / (value * value)
            )
        |> List.sum
        |> (*) 6
        |> sqrt


nilakantha : Int -> Float
nilakantha n =
    let
        additionalTerms =
            List.range 1 (n - 1)
                |> List.map
                    (\index ->
                        let
                            first =
                                toFloat (2 * index)

                            denominator =
                                first * (first + 1) * (first + 2)

                            sign =
                                if modBy 2 index == 1 then
                                    1

                                else
                                    -1
                        in
                        toFloat sign * 4 / denominator
                    )
                |> List.sum
    in
    3 + additionalTerms


converge : Float -> (Int -> Float) -> ( Int, Float )
converge eps a =
    seekConvergence eps a 2


seekConvergence : Float -> (Int -> Float) -> Int -> ( Int, Float )
seekConvergence eps a n =
    let
        current =
            a n

        previous =
            a (n - 1)
    in
    if abs (current - previous) < eps then
        ( n, current )

    else
        seekConvergence eps a (n + 1)
