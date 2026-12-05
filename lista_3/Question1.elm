module Question1 exposing (..)

import Set exposing (Set)


recaman : Int -> List Int
recaman n =
    if n <= 0 then
        []

    else
        generateRecaman n 1 0 (Set.singleton 0) [ 0 ]


generateRecaman : Int -> Int -> Int -> Set Int -> List Int -> List Int
generateRecaman limit step previous visited reversedTerms =
    if step >= limit then
        List.reverse reversedTerms

    else
        let
            next =
                nextTerm step previous visited
        in
        generateRecaman limit
            (step + 1)
            next
            (Set.insert next visited)
            (next :: reversedTerms)


firstAppearance : Int -> Int -> Maybe Int
firstAppearance x limit =
    if limit <= 0 then
        Nothing

    else
        findAppearance x limit 0 0 (Set.singleton 0)


findAppearance : Int -> Int -> Int -> Int -> Set Int -> Maybe Int
findAppearance target limit index current visited =
    if current == target then
        Just index

    else if index + 1 >= limit then
        Nothing

    else
        let
            nextIndex =
                index + 1

            next =
                nextTerm nextIndex current visited
        in
        findAppearance target
            limit
            nextIndex
            next
            (Set.insert next visited)


nextTerm : Int -> Int -> Set Int -> Int
nextTerm step previous visited =
    let
        candidate =
            previous - step
    in
    if candidate > 0 && not (Set.member candidate visited) then
        candidate

    else
        previous + step
