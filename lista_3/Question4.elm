module Question4 exposing (..)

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


type alias Produto =
    { nome : String
    , preco : Int
    , estoque : Int
    }


type Estado
    = Aguardando
    | Vendido String
    | CreditoInsuficiente Int
    | Esgotado String
    | ProdutoInexistente String
    | MoedaRecusada Int


type alias Model =
    { produtos : List Produto
    , credito : Int
    , bandeja : List Int
    , entregues : List String
    , estado : Estado
    }


type Msg
    = InserirMoeda Int
    | Escolher String
    | Cancelar
    | Retirar


init : Model
init =
    { produtos =
        [ { nome = "Suco", preco = 150, estoque = 2 }
        , { nome = "Chocolate", preco = 235, estoque = 5 }
        , { nome = "Pipoca", preco = 180, estoque = 0 }
        ]
    , credito = 0
    , bandeja = []
    , entregues = []
    , estado = Aguardando
    }


run : List Msg -> Model
run msgs =
    List.foldl update init msgs


estoqueDe : String -> Model -> Maybe Int
estoqueDe nome model =
    model.produtos
        |> List.filter (\produto -> produto.nome == nome)
        |> List.head
        |> Maybe.map .estoque


troco : Int -> List Int
troco valor =
    trocoComMoedas [ 100, 50, 25, 10, 5 ] valor


trocoComMoedas : List Int -> Int -> List Int
trocoComMoedas moedas valor =
    case moedas of
        [] ->
            []

        moeda :: restantes ->
            List.repeat (valor // moeda) moeda
                ++ trocoComMoedas restantes (modBy moeda valor)


update : Msg -> Model -> Model
update msg model =
    case msg of
        InserirMoeda valor ->
            if List.member valor [ 5, 10, 25, 50, 100 ] then
                { model | credito = model.credito + valor, estado = Aguardando }

            else
                { model | bandeja = model.bandeja ++ [ valor ], estado = MoedaRecusada valor }

        Escolher nome ->
            case model.produtos |> List.filter (\produto -> produto.nome == nome) |> List.head of
                Nothing ->
                    { model | estado = ProdutoInexistente nome }

                Just produto ->
                    if produto.estoque <= 0 then
                        { model | estado = Esgotado nome }

                    else if model.credito < produto.preco then
                        { model | estado = CreditoInsuficiente (produto.preco - model.credito) }

                    else
                        { model
                            | produtos = decrementStock nome model.produtos
                            , credito = 0
                            , bandeja = model.bandeja ++ troco (model.credito - produto.preco)
                            , entregues = model.entregues ++ [ nome ]
                            , estado = Vendido nome
                        }

        Cancelar ->
            { model
                | bandeja = model.bandeja ++ troco model.credito
                , credito = 0
                , estado = Aguardando
            }

        Retirar ->
            { model | bandeja = [], entregues = [], estado = Aguardando }


decrementStock : String -> List Produto -> List Produto
decrementStock nome produtos =
    case produtos of
        [] ->
            []

        produto :: restantes ->
            if produto.nome == nome then
                { produto | estoque = produto.estoque - 1 } :: restantes

            else
                produto :: decrementStock nome restantes
