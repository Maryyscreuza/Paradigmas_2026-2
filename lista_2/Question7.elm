module Question7 exposing (..)


runs : List Int -> List ( Int, Int )
runs digits =
    case digits of
        [] ->
            []

        digit :: rest ->
            collectRun digit 1 rest


collectRun : Int -> Int -> List Int -> List ( Int, Int )
collectRun digit count remaining =
    case remaining of
        nextDigit :: rest ->
            if nextDigit == digit then
                collectRun digit (count + 1) rest

            else
                ( count, digit ) :: runs remaining

        [] ->
            [ ( count, digit ) ]


next : List Int -> List Int
next digits =
    runs digits
        |> List.concatMap (\( count, digit ) -> [ count, digit ])


lookAndSay : Int -> List (List Int)
lookAndSay n =
    generateTerms n [ 1 ]


generateTerms : Int -> List Int -> List (List Int)
generateTerms remaining current =
    if remaining <= 0 then
        []

    else
        current :: generateTerms (remaining - 1) (next current)
