module Question2 exposing (..)

import Dict exposing (Dict)


type alias Stats =
    { endpoint : String
    , requests : Int
    , errors : Int
    , avgTime : Float
    }


type alias Totals =
    { requests : Int
    , errors : Int
    , totalTime : Float
    }

errorReport : List String -> List Stats
errorReport lines =
    lines
        |> List.filterMap parseLine
        |> List.foldl accumulate Dict.empty
        |> Dict.toList
        |> List.filterMap
            (\( endpoint, totals ) ->
                if totals.errors > 0 then
                    Just
                        { endpoint = endpoint
                        , requests = totals.requests
                        , errors = totals.errors
                        , avgTime = totals.totalTime /toFloat totals.requests
                        }

                else
                    Nothing
            )
        |> List.sortWith
            (\statsA statsB ->
                if statsA.errors > statsB.errors then
                    LT

                else if statsA.errors < statsB.errors then
                    GT 

                else
                    compare statsA.endpoint statsB.endpoint
            )


parseLine : String -> Maybe ( String, Int, Float )
parseLine line =
    case String.words line of 
        [ method, path, statusText, timeText ] ->
            case ( String.toInt statusText, parseTime timeText ) of
                ( Just status, Just responseTime ) ->
                    Just ( method ++ " " ++ path, status, responseTime )

                _ ->
                    Nothing

        _ ->
            Nothing


parseTime : String -> Maybe Float
parseTime timeText = 
    if String.endsWith "ms" timeText then
        timeText
            |> String.dropRight 2
            |> String.toFloat

    else
        Nothing


accumulate : ( String, Int, Float ) -> Dict String Totals -> Dict String Totals
accumulate ( endpoint, status, responseTime ) totalsByEndpoint =
    Dict.update endpoint
        (\maybeTotals ->
            let
                previous =
                    Maybe.withDefault
                        { requests = 0
                        , errors = 0
                        , totalTime = 0
                        }
                        maybeTotals
            in 
            Just
                { requests = previous.requests + 1
                , errors =
                    previous.errors
                        + (if status >= 500 && status <= 599 then
                            1
                            
                           else
                            0
                          )
                , totalTime = previous.totalTime + responseTime
                }
        )
        totalsByEndpoint