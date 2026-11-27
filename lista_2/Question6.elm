module Question6 exposing (..)

import Bitwise


errorPosition : List Int -> Int
errorPosition bits =
    bits 
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( position, bit ) result ->
                if bit == 1 then
                    Bitwise.xor result position

                else
                    result
            )
            0


correct : List Int -> List Int
correct bits =
    let
        position =
            errorPosition bits
    in 
    bits
        |> List.indexedMap
            (\index bit ->
                if index == position && position /= 0 then
                    Bitwise.xor bit 1

                else
                    bit
            )