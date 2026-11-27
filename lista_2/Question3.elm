module Question3 exposing (..)

import Dict exposing (Dict)


type alias Row =
    { team : String
    , points : Int
    , wins : Int
    , goalDiff : Int
    }


type alias Game =
    { home : String
    , homeGoals : Int
    , away : String
    , awayGoals : Int
    }

standings : List String -> List Row
standings lines =
    lines
        |> List.filterMap parseGame
        |> List.concatMap partialRows
        |> List.foldl accumulate Dict.empty
        |> Dict.values
        |> List.sortWith compareRows


parseGame : String -> Maybe Game 
parseGame line =
    case splitAtX (String.words line) of
        Just ( homePart, awayPart ) ->
            case ( List.reverse homePart, awayPart ) of
                ( homeGoalsText :: reversedHomeName, awayGoalsText :: awayName ) ->
                    case ( String.toInt homeGoalsText, String.toInt awayGoalsText ) of
                        ( Just homeGoals, Just awayGoals ) ->
                            let 
                                home =
                                    reversedHomeName |> List.reverse |> String.join " "

                                away =
                                    String.join " " awayName
                            in 
                            if String.isEmpty home || String.isEmpty away || homeGoals < 0 || awayGoals < 0 then
                                Nothing


                            else
                                Just
                                    { home = home
                                    , homeGoals = homeGoals
                                    , away = away
                                    , awayGoals = awayGoals
                                    }

                        _ -> 
                            Nothing

                _ ->
                    Nothing

        Nothing ->
            Nothing


splitAtX : List String -> Maybe ( List String, List String )
splitAtX tokens =
    let
        findSeparator reversedBefore remaining = 
            case remaining of
                [] ->
                    Nothing

                "x" :: after ->
                    Just ( List.reverse reversedBefore, after )

                token :: after ->
                    findSeparator (token :: reversedBefore) after
    in
    findSeparator [] tokens


partialRows : Game -> List Row
partialRows game =
    let
        homeWon =
            game.homeGoals > game.awayGoals

        awayWon =
            game.awayGoals > game.homeGoals

        draw =
            game.homeGoals == game.awayGoals
    in
    [ { team = game.home
      , points = 
            if homeWon then
                3

            else if draw then
                1

            else
                0

      , wins =
            if homeWon then
                1

            else
                0
      , goalDiff = game.homeGoals - game.awayGoals
      }
    , { team = game.away
      , points =
            if awayWon then
                3

            else if draw then
                1

            else
                0
      , wins =
            if awayWon then
                1

            else 
                0
      , goalDiff = game.awayGoals - game.homeGoals
      }
    ]


accumulate : Row -> Dict String Row -> Dict String Row
accumulate partial rowsByTeam =
    Dict.update partial.team
        (\maybeCurrent ->
            case maybeCurrent of
                Just current ->
                    Just
                        { current
                            | points = current.points + partial.points
                            , wins = current.wins + partial.wins
                            , goalDiff = current.goalDiff + partial.goalDiff
                        }

                Nothing ->
                    Just partial
        )
        rowsByTeam


compareRows : Row -> Row -> Order
compareRows rowA rowB =
    case compare rowB.points rowA.points of
        EQ ->
            case compare rowB.wins rowA.wins of
                EQ ->
                    case compare rowB.goalDiff rowA.goalDiff of
                        EQ ->
                            compare rowA.team rowB.team

                        order ->
                            order

                order ->
                    order

        order ->
            order