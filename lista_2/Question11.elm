module Question11 exposing (..)


nextRow : List Char -> Char -> List Int -> List Int
nextRow bs c prev =
    case prev of
        [] ->
            []

        first :: remainingPrev ->
            let
                step char ( left, ( diagonal, previous ), rowAccum ) =
                    case previous of
                        above :: rest ->
                            let
                                cost =
                                    if char == c then
                                        0

                                    else
                                        1

                                distance =
                                    min (above + 1) (min (left + 1) (diagonal + cost))
                            in
                            ( distance, ( above, rest ), distance :: rowAccum )

                        [] ->
                            ( left + 1, ( diagonal, [] ), (left + 1) :: rowAccum )

                ( _, _, reversedRow ) =
                    List.foldl step ( first + 1, ( first, remainingPrev ), [ first + 1 ] ) bs
            in
            List.reverse reversedRow


levenshtein : String -> String -> Int
levenshtein a b =
    let
        initialRow =
            List.range 0 (String.length b)

        finalRow =
            List.foldl (nextRow (String.toList b)) initialRow (String.toList a)
    in
    finalRow
        |> List.reverse
        |> List.head
        |> Maybe.withDefault 0


closest : String -> List String -> Maybe String
closest word candidates =
    let
        closestSoFar candidate best =
            let
                distance =
                    levenshtein word candidate
            in
            case best of
                Nothing ->
                    Just ( candidate, distance )

                Just ( bestWord, bestDistance ) ->
                    if distance < bestDistance then
                        Just ( candidate, distance )

                    else
                        Just ( bestWord, bestDistance )
    in
    List.foldl closestSoFar Nothing candidates
        |> Maybe.map Tuple.first
