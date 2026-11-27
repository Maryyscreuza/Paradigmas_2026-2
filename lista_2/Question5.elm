module Question5 exposing (..)


beastNumber : String -> Int
beastNumber text =
    text
        |> String.toList
        |> List.map letterValue
        |> List.sum 


letterValue : Char -> Int 
letterValue character =
    let 
        normalized =
            character 
                |> Char.toLower
                |> normalizeAccent

        code =
            Char.toCode normalized
    in 
    if code >= Char.toCode 'a' && code <= Char.toCode 'i' then
        code - Char.toCode 'a' + 1

    else if code >= Char.toCode 'j' && code <= Char.toCode 'r' then
        (code - Char.toCode 'j' + 1) * 10

    else if code >= Char.toCode 's' && code <= Char.toCode 'z' then
        (code - Char.toCode 's' + 1) * 100

    else
        0


normalizeAccent : Char -> Char
normalizeAccent character =
    case character of
        'á' ->
            'a'

        'à' ->
            'a'

        'â' ->
            'a'

        'ã' ->
            'a'

        'é' ->
            'e'

        'ê' ->
            'e'

        'í' ->
            'i'

        'ó' ->
            'o'

        'ô' ->
            'o'

        'õ' ->
            'o'

        'ú' ->
            'u'

        'ü' ->
            'u'

        'ç' ->
            'c'

        _ ->
            character


isBeast : String -> Bool
isBeast text =
    beastNumber text == 666