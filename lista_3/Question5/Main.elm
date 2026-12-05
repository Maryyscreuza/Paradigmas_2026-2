module Main exposing (..)


type alias Zipper =
    { before : List c
    , after : List c
    }


type Edit
    = Left
    | Right
    | Home
    | End
    | Insert c
    | Backspace
    | Delete
    | WordLeft
    | WordRight


run : List Edit -> Zipper -> Zipper
run edits zipper =
    List.foldl apply zipper edits


typing : String -> List Edit
typing text =
    List.map Insert (String.toList text)


fromString : String -> Zipper
fromString text =
    { before = [], after = String.toList text }


toString : Zipper -> String
toString z =
    String.fromList (List.reverse z.before ++ z.after)


left : Zipper -> Zipper
left z =
    case z.before of
        [] ->
            z

        c :: remaining ->
            { before = remaining, after = c :: z.after }


right : Zipper -> Zipper
right z =
    case z.after of
        [] ->
            z

        c :: remaining ->
            { before = c :: z.before, after = remaining }


home : Zipper -> Zipper
home z =
    case z.before of
        [] ->
            z

        _ ->
            home (left z)


end : Zipper -> Zipper
end z =
    case z.after of
        [] ->
            z

        _ ->
            end (right z)


insert : c -> Zipper -> Zipper
insert c z =
    { z | before = c :: z.before }


backspace : Zipper -> Zipper
backspace z =
    case z.before of
        [] ->
            z

        _ :: remaining ->
            { z | before = remaining }


delete : Zipper -> Zipper
delete z =
    case z.after of
        [] ->
            z

        _ :: remaining ->
            { z | after = remaining }


wordRight : Zipper -> Zipper
wordRight z =
    case z.after of
        c :: _ ->
            if c == ' ' then
                wordRight (right z)

            else
                wordRightThroughWord z

        [] ->
            z


wordRightThroughWord : Zipper -> Zipper
wordRightThroughWord z =
    case z.after of
        c :: _ ->
            if c == ' ' then
                z

            else
                wordRightThroughWord (right z)

        [] ->
            z


wordLeft : Zipper -> Zipper
wordLeft z =
    case z.before of
        c :: _ ->
            if c == ' ' then
                wordLeft (left z)

            else
                wordLeftThroughWord z

        [] ->
            z


wordLeftThroughWord : Zipper -> Zipper
wordLeftThroughWord z =
    case z.before of
        c :: _ ->
            if c == ' ' then
                z

            else
                wordLeftThroughWord (left z)

        [] ->
            z


apply : Edit -> Zipper -> Zipper
apply edit z =
    case edit of
        Left ->
            left z

        Right ->
            right z

        Home ->
            home z

        End ->
            end z

        Insert c ->
            insert c z

        Backspace ->
            backspace z

        Delete ->
            delete z

        WordLeft ->
            wordLeft z

        WordRight ->
            wordRight z
