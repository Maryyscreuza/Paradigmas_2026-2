module Question4 exposing (..)

import Set


type alias Ballot =
    List String


floresta : List Ballot
floresta =
    List.repeat 4 [ "leão", "coruja", "macaco" ]
        ++ List.repeat 3 [ "elefante", "leão", "macaco" ]
        ++ List.repeat 2 [ "coruja", "elefante", "macaco" ]


condorcetWinner : List Ballot -> Maybe String
condorcetWinner ballots =
    let 
        candidates =
            ballots
                |> List.concat
                |> Set.fromList

        defeatsAll candidate =
            candidates
                |> Set.remove candidate
                |> Set.toList
                |> List.all (\opponent -> beats ballots candidate opponent)

    in 
    candidates
        |> Set.toList
        |> List.filter defeatsAll
        |> List.head


beats : List Ballot -> String -> String -> Bool
beats ballots candidate opponent = 
    let 
        ( candidateVotes, opponentVotes ) =
            List.foldl
                (\ballot ( candidateCount, opponentCount ) ->
                    case preference ballot candidate opponent of
                        Just preferred ->
                            if preferred == candidate then
                                ( candidateCount + 1, opponentCount )

                            else
                                ( candidateCount, opponentCount + 1 )

                        Nothing ->
                            ( candidateCount, opponentCount )
                )
                ( 0, 0 )
                ballots
    in 
    candidateVotes > opponentVotes


preference : Ballot -> String -> String -> Maybe String
preference ballot candidate opponent = 
    case ( rank candidate ballot, rank opponent ballot ) of
        ( Just candidateRank, Just opponentRank ) ->
            if candidateRank < opponentRank then
                Just candidate

            else
                Just opponent

        ( Just _, Nothing ) ->
            Just candidate

        ( Nothing, Just _ ) ->
            Just opponent

        ( Nothing, Nothing ) ->
            Nothing


rank : String -> Ballot -> Maybe Int 
rank candidate ballot = 
    rankHelp candidate ballot 0


rankHelp : String -> Ballot -> Int -> Maybe Int 
rankHelp candidate ballot index =
    case ballot of
        [] ->
            Nothing

        name :: rest ->
            if name == candidate then
                Just index

            else 
                rankHelp candidate rest (index + 1)