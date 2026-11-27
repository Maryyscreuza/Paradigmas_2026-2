module Question1 exposing (..)

import Dict exposing (Dict)
import Set exposing (Set)


punctuation : String
punctuation =
    ".,;:!?\"'()"


stopWords : Set String
stopWords =
    Set.fromList [ "a", "o", "as", "os", "e", "de", "do", "da", "dos", "das", "que", "em", "no", "na", "um", "uma", "onde", "como", "aqui", "lá", "se", "com", "por", "para" ]


cancao : String
cancao =
    """Eu sou a chuva que lança a areia do Saara
Sobre os automóveis de Roma
Eu sou a sereia que dança
A destemida Iara
Água e folha da Amazônia
Eu sou a sombra da voz da matriarca da Roma Negra
Você não me pega
Você nem chega a me ver
Meu som te cega, careta, quem é você?
Que não sentiu o suingue de Henri Salvador
Que não seguiu o Olodum balançando o Pelô
E que não riu com a risada de Andy Warhol
Que não, que não e nem disse que não"""


topWords : Int -> String -> List ( String, Int )
topWords n text =
    text
        |> String.toLower
        |> String.words 
        |> List.map
            (\word ->
                String.filter
                    (\character -> not (String.contains (String.fromChar character) punctuation))
                    word
            )
        |> List.filter (\word -> not (String.isEmpty word) && not (Set.member word stopWords))
        |> List.foldl
            (\word counts ->
                Dict.update word
                    (\count -> Just (Maybe.withDefault 0 count + 1))
                    counts
            )
            Dict.empty 
        |> Dict.toList
        |> List.sortWith
            (\( wordA, countA ) ( wordB, countB ) ->
                if countA > countB then
                    LT

                else if countA < countB then
                    GT

                else
                    compare wordA wordB
            )
        |> List.take n