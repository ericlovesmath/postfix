module Main exposing (main)

import Browser
import Calc exposing (Calc, Instruction(..), Operator(..))
import Entry exposing (Entry, Input(..))
import Format
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)


main : Program () Model Msg
main =
    Browser.sandbox { init = init, update = update, view = view }



-- MODEL


type alias Model =
    { calc : Calc
    , entry : Maybe Entry
    , error : Maybe Calc.Error
    }


init : Model
init =
    { calc = Calc.empty, entry = Nothing, error = Nothing }



-- UPDATE


type Msg
    = Typed Input
    | Delete
    | ChangeSign
    | Enter
    | Pressed Instruction


update : Msg -> Model -> Model
update msg model =
    case ( msg, model.entry ) of
        ( Typed input, entry ) ->
            edit (Just (Entry.add input entry)) model

        ( Delete, Just entry ) ->
            edit (Entry.delete entry) model

        ( ChangeSign, Just entry ) ->
            edit (Just (Entry.negate entry)) model

        ( Enter, Just _ ) ->
            run [] model

        ( Delete, Nothing ) ->
            run [ Drop ] model

        ( ChangeSign, Nothing ) ->
            run [ Negate ] model

        ( Enter, Nothing ) ->
            run [ Dup ] model

        ( Pressed instruction, _ ) ->
            run [ instruction ] model


edit : Maybe Entry -> Model -> Model
edit entry model =
    { model | entry = entry, error = Nothing }


run : List Instruction -> Model -> Model
run instructions model =
    case Calc.run (pending model.entry ++ instructions) model.calc of
        Ok calc ->
            { model | calc = calc, entry = Nothing, error = Nothing }

        Err error ->
            { model | error = Just error }


pending : Maybe Entry -> List Instruction
pending entry =
    case entry of
        Just number ->
            [ Push (Entry.toFloat number) ]

        Nothing ->
            []



-- VIEW


view : Model -> Html Msg
view model =
    div []
        [ div [] (stack model)
        , line Entry.toString model.entry
        , line Calc.errorToString model.error
        , div [] (List.map (div []) keys)
        ]


{-| A line of text, blank when there is nothing to show.
-}
line : (a -> String) -> Maybe a -> Html msg
line show value =
    div [] [ text (value |> Maybe.map show |> Maybe.withDefault "") ]


{-| Oldest value first, so the top of the stack sits just above the entry.
-}
stack : Model -> List (Html Msg)
stack model =
    case ( Calc.stack model.calc, model.entry ) of
        ( [], Nothing ) ->
            [ text "type a number, then ENTER" ]

        ( values, _ ) ->
            values
                |> List.reverse
                |> List.map (\value -> div [] [ text (Format.number value) ])


{-| The keypad, row by row.
-}
keys : List (List (Html Msg))
keys =
    let
        digit n =
            key (String.fromInt n) (Typed (Digit n))

        operator label op =
            key label (Pressed (Binary op))
    in
    [ [ key "CLR" (Pressed Clear), key "SWAP" (Pressed Swap), key "±" ChangeSign, operator "÷" Divide ]
    , [ digit 7, digit 8, digit 9, operator "×" Multiply ]
    , [ digit 4, digit 5, digit 6, operator "−" Subtract ]
    , [ digit 1, digit 2, digit 3, operator "+" Add ]
    , [ digit 0, key "." (Typed Point), key "DEL" Delete, key "ENTER" Enter ]
    ]


key : String -> Msg -> Html Msg
key label msg =
    button [ onClick msg ] [ text label ]
