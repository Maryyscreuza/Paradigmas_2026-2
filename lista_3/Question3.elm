module Question3 exposing (..)

import Array exposing (Array)


type alias Game =
    Array (Array Bool)


fromStrings : List String -> Game
fromStrings rows =
    rows
        |> List.map (String.toList >> List.map ((==) '#') >> Array.fromList)
        |> Array.fromList


step : Game -> Game
step game =
    game
        |> Array.indexedMap
            (\rowIndex row ->
                row
                    |> Array.indexedMap
                        (\columnIndex alive ->
                            let
                                neighbors = 
                                    countNeighbors rowIndex columnIndex game
                            in 
                            if alive then
                                neighbors == 2 || neighbors == 3

                            else
                                neighbors == 3
                        )
            )


countNeighbors : Int -> Int -> Game -> Int
countNeighbors rowIndex columnIndex game =
    List.range -1 1
        |> List.concatMap
            (\rowOffset ->
                List.range -1 1
                    |> List.filterMap
                        (\columnOffset ->
                            if rowOffset == 0 && columnOffset == 0 then
                                Nothing

                            else
                                getCell (rowIndex + rowOffset) (columnIndex + columnOffset) game
                                    |> Just
                        )
            )
        |> List.filter identity
        |> List.length


getCell : Int -> Int -> Game -> Bool
getCell rowIndex columnIndex game = 
    Array.get rowIndex game
        |> Maybe.andThen (Array.get columnIndex)
        |> Maybe.withDefault False