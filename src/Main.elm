module Main exposing (Keypad(..), Model, Msg(..), init, main, update)

import Browser
import Calc exposing (Calc, Instruction(..), Name, Operator(..))
import Entry exposing (Entry, Input(..))
import Format
import Html exposing (Html, aside, button, div, hr, li, main_, ol, output, p, section, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


main : Program () Model Msg
main =
    Browser.sandbox { init = init, update = update, view = view }



-- MODEL


type alias Model =
    { calc : Calc
    , history : List Calc
    , entry : Maybe Entry
    , error : Maybe Calc.Error
    , keypad : Keypad
    }


{-| After STO or PURGE, the keypad shows letters to pick the variable.
-}
type Keypad
    = Numbers
    | Storing
    | Forgetting


init : Model
init =
    { calc = Calc.empty, history = [], entry = Nothing, error = Nothing, keypad = Numbers }



-- UPDATE


type Msg
    = Typed Input
    | Delete
    | ChangeSign
    | Enter
    | Pressed Instruction
    | Show Keypad
    | Undo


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
            run [ instruction ] { model | keypad = Numbers }

        ( Show keypad, _ ) ->
            { model | keypad = keypad }

        ( Undo, _ ) ->
            undo model


edit : Maybe Entry -> Model -> Model
edit entry model =
    { model | entry = entry, error = Nothing }


run : List Instruction -> Model -> Model
run instructions model =
    case Calc.run (pending model.entry ++ instructions) model.calc of
        Ok calc ->
            { model | calc = calc, history = model.calc :: model.history, entry = Nothing, error = Nothing }

        Err error ->
            { model | error = Just error }


undo : Model -> Model
undo model =
    case model.history of
        previous :: older ->
            { model | calc = previous, history = older, error = Nothing }

        [] ->
            model


pending : Maybe Entry -> List Instruction
pending =
    Maybe.map (Entry.toFloat >> Push >> List.singleton) >> Maybe.withDefault []



-- VIEW


view : Model -> Html Msg
view model =
    main_ []
        [ section [] [ variables (Calc.variables model.calc), stack (Calc.stack model.calc) ]
        , hr [] []
        , output [] [ maybeText Entry.toString model.entry ]
        , p [] [ maybeText Calc.errorToString model.error ]
        , div [] (List.map (div []) (keys model.keypad))
        ]


maybeText : (a -> String) -> Maybe a -> Html msg
maybeText show value =
    text (value |> Maybe.map show |> Maybe.withDefault "")


{-| Tap a variable to recall it.
-}
variables : List ( Name, Float ) -> Html Msg
variables =
    List.map variable >> aside []


variable : ( Name, Float ) -> Html Msg
variable ( name, value ) =
    key Number (Calc.nameToString name ++ " = " ++ Format.number value) (Pressed (Recall name))


{-| Top of the stack first; the stylesheet lays it out bottom-up, just above the entry.
-}
stack : List Float -> Html Msg
stack =
    List.map (\value -> li [] [ text (Format.number value) ]) >> ol []


{-| The keypad, row by row.
-}
keys : Keypad -> List (List (Html Msg))
keys keypad =
    case keypad of
        Numbers ->
            numbers

        Storing ->
            letters Store

        Forgetting ->
            letters Forget


numbers : List (List (Html Msg))
numbers =
    let
        digit n =
            key Number (String.fromInt n) (Typed (Digit n))

        operator label op =
            key Operation label (Pressed (Binary op))

        command =
            key Command
    in
    [ [ command "STO" (Show Storing), command "PURGE" (Show Forgetting), command "CLR" (Pressed Clear), command "SWAP" (Pressed Swap) ]
    , [ digit 7, digit 8, digit 9, operator "÷" Divide ]
    , [ digit 4, digit 5, digit 6, operator "×" Multiply ]
    , [ digit 1, digit 2, digit 3, operator "−" Subtract ]
    , [ digit 0, key Number "." (Typed Point), key Number "±" ChangeSign, operator "+" Add ]
    , [ command "DEL" Delete, command "UNDO" Undo, key Operation "ENTER" Enter ]
    ]


letters : (Name -> Instruction) -> List (List (Html Msg))
letters instruction =
    let
        letter name =
            key Number (Calc.nameToString name) (Pressed (instruction name))
    in
    [ List.map letter Calc.letters ++ [ key Command "CANCEL" (Show Numbers) ] ]



-- KEYS


{-| CSS Role
-}
type Role
    = Number
    | Operation
    | Command


key : Role -> String -> Msg -> Html Msg
key role label msg =
    button [ class (roleToString role), onClick msg ] [ text label ]


roleToString : Role -> String
roleToString role =
    case role of
        Number ->
            "number"

        Operation ->
            "operation"

        Command ->
            "command"
