module Desenho exposing (main)

{-| Desenho da sequência de Recamán, como no vídeo do Numberphile.

Este módulo depende do seu módulo `Main`, que deve exportar a função
`recaman : Int -> List Int`. Para rodar:

    elm init
    elm install elm/svg
    -- copie Desenho.elm e o seu Main.elm para src/
    elm reactor

e abra src/Desenho.elm no navegador.

-}

import Browser
import Html exposing (Html, div, input, text)
import Html.Attributes as Attr exposing (style)
import Html.Events exposing (onInput)
import Main exposing (recaman)
import Svg exposing (Svg, path, svg)
import Svg.Attributes exposing (d, fill, stroke, strokeWidth, viewBox)



-- MODEL


type alias Model =
    { terms : Int }


init : Model
init =
    { terms = 60 }



-- UPDATE


type Msg
    = SetTerms String


update : Msg -> Model -> Model
update msg model =
    case msg of
        SetTerms s ->
            { model | terms = Maybe.withDefault model.terms (String.toInt s) }



-- VIEW


view : Model -> Html Msg
view model =
    let
        values =
            recaman model.terms
    in
    div [ style "font-family" "sans-serif", style "padding" "16px" ]
        [ div [ style "margin-bottom" "8px" ]
            [ text "Termos: "
            , input
                [ Attr.type_ "range"
                , Attr.min "1"
                , Attr.max "200"
                , Attr.value (String.fromInt model.terms)
                , onInput SetTerms
                ]
                []
            , text (" " ++ String.fromInt model.terms)
            ]
        , drawing values
        , div [ style "margin-top" "8px", style "color" "#666", style "word-break" "break-word" ]
            [ text (String.join ", " (List.map String.fromInt values)) ]
        ]


drawing : List Int -> Svg msg
drawing values =
    let
        top =
            toFloat (Maybe.withDefault 1 (List.maximum values) |> max 1)

        margin =
            top * 0.02

        box =
            [ -margin, -top / 2 - margin, top + 2 * margin, top + 2 * margin ]
    in
    svg
        [ viewBox (String.join " " (List.map String.fromFloat box))
        , style "width" "100%"
        , style "max-height" "80vh"
        , style "background" "#fff"
        , style "border" "1px solid #ccc"
        ]
        (List.indexedMap (arc (top / 400)) (pairs values))


pairs : List a -> List ( a, a )
pairs list =
    List.map2 Tuple.pair list (List.drop 1 list)


{-| Semicírculo de `a` até `b`: os arcos de índice par ficam acima da reta e
os de índice ímpar, abaixo.
-}
arc : Float -> Int -> ( Int, Int ) -> Svg msg
arc width i ( a, b ) =
    let
        radius =
            toFloat (abs (b - a)) / 2

        above =
            modBy 2 i == 0

        sweep =
            if above == (b > a) then
                "1"

            else
                "0"

        r =
            String.fromFloat radius
    in
    path
        [ d
            (String.join " "
                [ "M", String.fromInt a, "0", "A", r, r, "0", "0", sweep, String.fromInt b, "0" ]
            )
        , fill "none"
        , stroke "#3b5bdb"
        , strokeWidth (String.fromFloat width)
        ]
        []



-- MAIN


main : Program () Model Msg
main =
    Browser.sandbox
        { init = init
        , update = update
        , view = view
        }
