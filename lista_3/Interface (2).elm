module Interface exposing (main)

{-| Editor de uma linha que usa o módulo `Main`, a sua solução.

O módulo `Main` deve exportar `Zipper`, `Edit(..)`, `apply`, `fromString`,
`run`, `toString` e `typing`. Para rodar:

    elm init
    elm install elm/json
    -- copie Interface.elm e o seu Main.elm para src/
    elm reactor

e abra src/Interface.elm no navegador. Clique no editor para dar foco a ele.

-}

import Browser
import Browser.Dom as Dom
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (id, style, tabindex)
import Html.Events exposing (onClick, preventDefaultOn)
import Json.Decode as Decode exposing (Decoder)
import Main as Zipper exposing (Edit(..), Zipper)
import Task



-- MODEL


type alias Model =
    { zipper : Zipper
    , history : List String
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { zipper = Zipper.run (Zipper.typing "Olá, zipper!") (Zipper.fromString "")
      , history = []
      }
    , focusEditor
    )


focusEditor : Cmd Msg
focusEditor =
    Task.attempt (\_ -> NoOp) (Dom.focus "editor")



-- UPDATE


type Msg
    = Key Edit
    | Reset
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Key edit ->
            ( { zipper = Zipper.apply edit model.zipper
              , history = List.take 12 (describe edit :: model.history)
              }
            , Cmd.none
            )

        Reset ->
            ( { zipper = Zipper.fromString "", history = [] }, focusEditor )

        NoOp ->
            ( model, Cmd.none )


describe : Edit -> String
describe edit =
    case edit of
        Left ->
            "Left"

        Right ->
            "Right"

        Home ->
            "Home"

        End ->
            "End"

        Insert c ->
            "Insert '" ++ String.fromChar c ++ "'"

        Backspace ->
            "Backspace"

        Delete ->
            "Delete"

        WordLeft ->
            "WordLeft"

        WordRight ->
            "WordRight"



-- TECLADO


{-| Traduz um evento keydown em um comando. As teclas reconhecidas têm o
comportamento padrão do navegador cancelado (rolar a página, voltar etc.).
-}
keyDecoder : Decoder ( Msg, Bool )
keyDecoder =
    Decode.map3 toEdit
        (Decode.field "key" Decode.string)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.field "altKey" Decode.bool)
        |> Decode.andThen
            (\result ->
                case result of
                    Just edit ->
                        Decode.succeed ( Key edit, True )

                    Nothing ->
                        Decode.fail "tecla ignorada"
            )


toEdit : String -> Bool -> Bool -> Maybe Edit
toEdit key ctrl alt =
    case ( key, ctrl ) of
        ( "ArrowLeft", True ) ->
            Just WordLeft

        ( "ArrowRight", True ) ->
            Just WordRight

        ( "ArrowLeft", False ) ->
            Just Left

        ( "ArrowRight", False ) ->
            Just Right

        ( "Home", _ ) ->
            Just Home

        ( "End", _ ) ->
            Just End

        ( "Backspace", _ ) ->
            Just Backspace

        ( "Delete", _ ) ->
            Just Delete

        _ ->
            case String.toList key of
                [ c ] ->
                    if ctrl || alt then
                        Nothing

                    else
                        Just (Insert c)

                _ ->
                    Nothing



-- VIEW


view : Model -> Html Msg
view model =
    let
        z =
            model.zipper
    in
    div [ style "font-family" "sans-serif", style "padding" "16px", style "max-width" "720px" ]
        [ div
            [ id "editor"
            , tabindex 0
            , preventDefaultOn "keydown" keyDecoder
            , style "font-family" "monospace"
            , style "font-size" "22px"
            , style "white-space" "pre"
            , style "padding" "8px 10px"
            , style "border" "2px solid #888"
            , style "border-radius" "4px"
            , style "min-height" "1.4em"
            , style "outline-color" "#3b6ea8"
            , style "overflow-x" "auto"
            ]
            [ text (String.fromList (List.reverse z.before))
            , span
                [ style "border-left" "2px solid #c33"
                , style "margin-right" "-2px"
                ]
                []
            , text (String.fromList z.after)
            ]
        , div [ style "margin-top" "12px", style "font-family" "monospace" ]
            [ div [] [ text ("before = " ++ showChars z.before) ]
            , div [] [ text ("after  = " ++ showChars z.after) ]
            ]
        , div [ style "margin-top" "12px", style "color" "#666" ]
            [ text "Setas movem o cursor, Ctrl+setas pulam palavras, Home/End vão às pontas, Backspace/Delete apagam." ]
        , div [ style "margin-top" "8px" ]
            [ button [ onClick Reset ] [ text "Limpar" ] ]
        , div [ style "margin-top" "12px", style "color" "#444", style "font-family" "monospace" ]
            (text "Últimos comandos: " :: List.map (\s -> div [] [ text s ]) model.history)
        ]


showChars : List Char -> String
showChars chars =
    "[" ++ String.join ", " (List.map (\c -> "'" ++ String.fromChar c ++ "'") chars) ++ "]"



-- MAIN


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }
