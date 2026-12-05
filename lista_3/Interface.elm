module Interface exposing (main)

{-| Interface web para o Jogo da Vida.

Este módulo depende do módulo `Main`, a sua solução, que deve exportar o tipo
`Game` e a função `step : Game -> Game`. Para rodar:

    elm init
    elm install elm/time
    -- copie Interface.elm e o seu Main.elm para src/
    elm reactor

e abra src/Interface.elm no navegador.

-}

import Array exposing (Array)
import Browser
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (disabled, style)
import Html.Events exposing (onClick)
import Main exposing (Game, step)
import Time



-- CONFIGURAÇÃO


rows : Int
rows =
    30


cols : Int
cols =
    40


cellSize : Int
cellSize =
    16



-- MODEL


type alias Model =
    { game : Game
    , running : Bool
    , generation : Int
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { game = fromCells glider, running = False, generation = 0 }, Cmd.none )


empty : Game
empty =
    Array.repeat rows (Array.repeat cols False)


fromCells : List ( Int, Int ) -> Game
fromCells cells =
    List.foldl (\( i, j ) g -> set i j True g) empty cells


set : Int -> Int -> Bool -> Game -> Game
set i j value game =
    case Array.get i game of
        Just row ->
            Array.set i (Array.set j value row) game

        Nothing ->
            game


get : Int -> Int -> Game -> Bool
get i j game =
    Array.get i game
        |> Maybe.andThen (Array.get j)
        |> Maybe.withDefault False



-- PADRÕES


glider : List ( Int, Int )
glider =
    [ ( 1, 2 ), ( 2, 3 ), ( 3, 1 ), ( 3, 2 ), ( 3, 3 ) ]


blinker : List ( Int, Int )
blinker =
    [ ( 14, 18 ), ( 14, 19 ), ( 14, 20 ) ]


rPentomino : List ( Int, Int )
rPentomino =
    [ ( 13, 20 ), ( 13, 21 ), ( 14, 19 ), ( 14, 20 ), ( 15, 20 ) ]


gliderGun : List ( Int, Int )
gliderGun =
    [ ( 5, 1 ), ( 5, 2 ), ( 6, 1 ), ( 6, 2 ), ( 5, 11 ), ( 6, 11 ), ( 7, 11 ), ( 4, 12 ), ( 8, 12 ), ( 3, 13 ), ( 9, 13 ), ( 3, 14 ), ( 9, 14 ), ( 6, 15 ), ( 4, 16 ), ( 8, 16 ), ( 5, 17 ), ( 6, 17 ), ( 7, 17 ), ( 6, 18 ), ( 3, 21 ), ( 4, 21 ), ( 5, 21 ), ( 3, 22 ), ( 4, 22 ), ( 5, 22 ), ( 2, 23 ), ( 6, 23 ), ( 1, 25 ), ( 2, 25 ), ( 6, 25 ), ( 7, 25 ), ( 3, 35 ), ( 4, 35 ), ( 3, 36 ), ( 4, 36 ) ]



-- UPDATE


type Msg
    = Toggle Int Int
    | Step
    | Tick Time.Posix
    | PlayPause
    | Clear
    | Load (List ( Int, Int ))


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Toggle i j ->
            ( { model | game = set i j (not (get i j model.game)) model.game }, Cmd.none )

        Step ->
            ( advance model, Cmd.none )

        Tick _ ->
            ( advance model, Cmd.none )

        PlayPause ->
            ( { model | running = not model.running }, Cmd.none )

        Clear ->
            ( { model | game = empty, running = False, generation = 0 }, Cmd.none )

        Load cells ->
            ( { model | game = fromCells cells, running = False, generation = 0 }, Cmd.none )


advance : Model -> Model
advance model =
    { model | game = step model.game, generation = model.generation + 1 }


subscriptions : Model -> Sub Msg
subscriptions model =
    if model.running then
        Time.every 120 Tick

    else
        Sub.none



-- VIEW


view : Model -> Html Msg
view model =
    div [ style "font-family" "sans-serif", style "padding" "16px" ]
        [ div [ style "margin-bottom" "8px", style "display" "flex", style "gap" "6px", style "flex-wrap" "wrap" ]
            [ button [ onClick PlayPause ]
                [ text
                    (if model.running then
                        "Pausar"

                     else
                        "Iniciar"
                    )
                ]
            , button [ onClick Step, disabled model.running ] [ text "Passo" ]
            , button [ onClick Clear ] [ text "Limpar" ]
            , button [ onClick (Load glider) ] [ text "Glider" ]
            , button [ onClick (Load blinker) ] [ text "Blinker" ]
            , button [ onClick (Load rPentomino) ] [ text "R-pentominó" ]
            , button [ onClick (Load gliderGun) ] [ text "Canhão de gliders" ]
            , text ("Geração " ++ String.fromInt model.generation)
            ]
        , div
            [ style "display" "inline-grid"
            , style "grid-template-columns" ("repeat(" ++ String.fromInt cols ++ ", " ++ String.fromInt cellSize ++ "px)")
            , style "gap" "1px"
            , style "background" "#ccc"
            , style "border" "1px solid #ccc"
            ]
            (model.game
                |> Array.toList
                |> List.indexedMap (\i row -> row |> Array.toList |> List.indexedMap (viewCell i))
                |> List.concat
            )
        , div [ style "margin-top" "8px", style "color" "#666" ]
            [ text "Clique em uma célula para trocar seu estado." ]
        ]


viewCell : Int -> Int -> Bool -> Html Msg
viewCell i j alive =
    div
        [ style "width" (String.fromInt cellSize ++ "px")
        , style "height" (String.fromInt cellSize ++ "px")
        , style "background"
            (if alive then
                "#222"

             else
                "#fff"
            )
        , style "cursor" "pointer"
        , onClick (Toggle i j)
        ]
        []



-- MAIN


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }
