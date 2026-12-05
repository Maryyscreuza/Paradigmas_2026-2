module Interface exposing (main)

{-| Interface web para a máquina de venda.

Este módulo depende do módulo `Main`, a sua solução, que deve exportar os tipos
`Estado(..)`, `Model`, `Msg(..)` e `Produto`, o valor `init` e as funções
`update` e `troco`. Para rodar:

    elm init
    -- copie Interface.elm e o seu Main.elm para src/
    elm reactor

e abra src/Interface.elm no navegador.

-}

import Browser
import Html exposing (Html, button, div, h2, li, p, text, ul)
import Html.Attributes exposing (disabled, style)
import Html.Events exposing (onClick)
import Main exposing (Estado(..), Model, Msg(..), Produto, init, update)



-- VIEW


view : Model -> Html Msg
view model =
    div [ style "font-family" "sans-serif", style "padding" "16px", style "max-width" "480px" ]
        [ h2 [] [ text "Máquina de venda" ]
        , div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px" ]
            (List.map viewProduto model.produtos ++ [ button [ onClick (Escolher "Café") ] [ text "Café (não existe)" ] ])
        , p [] [ text ("Crédito: " ++ centavos model.credito) ]
        , div [ style "display" "flex", style "gap" "6px", style "flex-wrap" "wrap" ]
            (List.map viewMoeda [ 5, 10, 25, 50, 100, 3 ]
                ++ [ button [ onClick Cancelar ] [ text "Cancelar" ] ]
            )
        , p [ style "padding" "8px", style "background" "#f3f3f3" ] [ text (mensagem model.estado) ]
        , h2 [] [ text "Bandeja" ]
        , ul []
            (List.map (\nome -> li [] [ text nome ]) model.entregues
                ++ List.map (\m -> li [] [ text ("moeda de " ++ centavos m) ]) model.bandeja
            )
        , button
            [ onClick Retirar
            , disabled (List.isEmpty model.bandeja && List.isEmpty model.entregues)
            ]
            [ text "Retirar" ]
        ]


viewProduto : Produto -> Html Msg
viewProduto produto =
    button [ onClick (Escolher produto.nome) ]
        [ text (produto.nome ++ " - " ++ centavos produto.preco ++ " (" ++ String.fromInt produto.estoque ++ " restantes)") ]


viewMoeda : Int -> Html Msg
viewMoeda valor =
    button [ onClick (InserirMoeda valor) ] [ text ("+ " ++ centavos valor) ]


mensagem : Estado -> String
mensagem estado =
    case estado of
        Aguardando ->
            "Insira moedas e escolha um produto."

        Vendido nome ->
            "Retire o seu " ++ nome ++ "."

        CreditoInsuficiente falta ->
            "Crédito insuficiente: faltam " ++ centavos falta ++ "."

        Esgotado nome ->
            nome ++ " esgotado."

        ProdutoInexistente nome ->
            "Produto inexistente: " ++ nome ++ "."

        MoedaRecusada valor ->
            "Moeda de " ++ centavos valor ++ " recusada."


centavos : Int -> String
centavos valor =
    "R$ " ++ String.fromInt (valor // 100) ++ "," ++ String.padLeft 2 '0' (String.fromInt (modBy 100 valor))



-- MAIN


main : Program () Model Msg
main =
    Browser.sandbox
        { init = init
        , update = update
        , view = view
        }
