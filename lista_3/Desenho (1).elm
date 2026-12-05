module Desenho exposing (main)

{-| Desenho do triângulo de Sierpinski.

Este módulo depende do seu módulo `Main`, que deve exportar o tipo `Triangle` e
a função `sierpinski : Int -> Triangle -> List Triangle`. Para rodar:

    elm init
    elm install elm/svg
    -- copie Desenho.elm e o seu Main.elm para src/
    elm reactor

e abra src/Desenho.elm no navegador.

-}

import Browser
import Main exposing (Triangle, sierpinski)
import Html exposing (Html, div, input, text)
import Html.Attributes as Attr exposing (style)
import Html.Events exposing (onInput)
import Svg exposing (Svg, polygon, svg)
import Svg.Attributes exposing (fill, points, viewBox)



-- MODEL


type alias Model =
    { depth : Int }


init : Model
init =
    { depth = 4 }



-- UPDATE


type Msg
    = SetDepth String


update : Msg -> Model -> Model
update msg model =
    case msg of
        SetDepth s ->
            { model | depth = Maybe.withDefault model.depth (String.toInt s) }



-- VIEW


{-| Triângulo equilátero de lado 1000, com a base embaixo (no SVG, o eixo y
cresce para baixo).
-}
outer : Triangle
outer =
    { a = ( 0, 866 ), b = ( 1000, 866 ), c = ( 500, 0 ) }


view : Model -> Html Msg
view model =
    let
        triangles =
            sierpinski model.depth outer
    in
    div [ style "font-family" "sans-serif", style "padding" "16px" ]
        [ div [ style "margin-bottom" "8px" ]
            [ text "Profundidade: "
            , input
                [ Attr.type_ "range"
                , Attr.min "0"
                , Attr.max "8"
                , Attr.value (String.fromInt model.depth)
                , onInput SetDepth
                ]
                []
            , text
                (" "
                    ++ String.fromInt model.depth
                    ++ " ("
                    ++ String.fromInt (List.length triangles)
                    ++ " triângulos)"
                )
            ]
        , svg
            [ viewBox "-10 -10 1020 886"
            , style "width" "100%"
            , style "max-height" "80vh"
            , style "background" "#fff"
            ]
            (List.map drawTriangle triangles)
        ]


drawTriangle : Triangle -> Svg msg
drawTriangle t =
    polygon
        [ points (String.join " " (List.map pointToString [ t.a, t.b, t.c ]))
        , fill "#3b5bdb"
        ]
        []


pointToString : ( Float, Float ) -> String
pointToString ( x, y ) =
    String.fromFloat x ++ "," ++ String.fromFloat y



-- MAIN


main : Program () Model Msg
main =
    Browser.sandbox
        { init = init
        , update = update
        , view = view
        }
