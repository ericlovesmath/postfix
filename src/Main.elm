port module Main exposing (Keypad(..), Model, Msg(..), init, load, main, shortcuts, update)

import Browser
import Calc exposing (Calc, Instruction(..), Name, Operator(..), Value)
import Codec
import Entry exposing (Entry, Input(..))
import Format
import Gesture exposing (Gesture)
import History exposing (History)
import Html exposing (Attribute, Html, aside, button, div, hr, li, main_, ol, output, p, section, small, span, strong, text)
import Json.Encode as Encode
import Key exposing (Key)


main : Program Encode.Value Model Msg
main =
    Browser.element
        { init = \saved -> ( load saved, Cmd.none )
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


port save : Encode.Value -> Cmd msg


port copy : String -> Cmd msg



-- MODEL


type alias Model =
    { calc : History Calc
    , entry : Maybe Entry
    , error : Maybe Calc.Error
    , keypad : Keypad
    , touch : Maybe Float
    }


{-| After STO, the keypad shows letters to pick the variable.
-}
type Keypad
    = Numbers
    | Storing


init : Model
init =
    { calc = History.init Calc.empty, entry = Nothing, error = Nothing, keypad = Numbers, touch = Nothing }


load : Encode.Value -> Model
load saved =
    Codec.decodeValue (History.codec Calc.codec) saved
        |> Result.map (\calc -> { init | calc = calc })
        |> Result.withDefault init



-- UPDATE


type Msg
    = Typed Input
    | Delete
    | ChangeSign
    | Enter
    | Pressed Instruction
    | Show Keypad
    | Undo
    | Touched Float
    | Lifted (Gesture Msg) Float
    | Copy Float


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Lifted gesture x ->
            case Maybe.andThen (\start -> Gesture.decide gesture start x) model.touch of
                Just next ->
                    update next { model | touch = Nothing }

                Nothing ->
                    ( { model | touch = Nothing }, Cmd.none )

        Copy number ->
            ( model, copy (Format.number number) )

        _ ->
            let
                next =
                    step msg model
            in
            ( next, save (Codec.encodeToValue (History.codec Calc.codec) next.calc) )


step : Msg -> Model -> Model
step msg model =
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
            { model | calc = History.undo model.calc, error = Nothing }

        ( Touched x, _ ) ->
            { model | touch = Just x }

        _ ->
            model


edit : Maybe Entry -> Model -> Model
edit entry model =
    { model | entry = entry, error = Nothing }


run : List Instruction -> Model -> Model
run instructions model =
    case Calc.run (pending model.entry ++ instructions) (History.current model.calc) of
        Ok calc ->
            { model | calc = History.push calc model.calc, entry = Nothing, error = Nothing }

        Err error ->
            { model | error = Just error }


pending : Maybe Entry -> List Instruction
pending =
    Maybe.map (Entry.toFloat >> Push >> List.singleton) >> Maybe.withDefault []


subscriptions : Model -> Sub Msg
subscriptions =
    shortcuts >> Key.onKeyDown


shortcuts : Model -> List ( String, Msg )
shortcuts model =
    let
        recallOrForget ( name, _ ) =
            [ ( Calc.nameToString name, Pressed (Recall name) )
            , ( String.toUpper (Calc.nameToString name), Pressed (Forget name) )
            ]
    in
    List.map Key.shortcutFor (List.concat (keys model.keypad))
        ++ List.concatMap recallOrForget (Calc.variables (History.current model.calc))
        ++ List.map (\top -> ( "⌘c", Copy top.number )) (List.take 1 (Calc.stack (History.current model.calc)))



-- VIEW


view : Model -> Html Msg
view model =
    let
        calc =
            History.current model.calc
    in
    main_ []
        [ section [] [ variables (Calc.variables calc), stack (Calc.stack calc) ]
        , hr [] []
        , output (swipe deleting) [ maybeText Entry.toString model.entry ]
        , p [] [ maybeText Calc.errorToString model.error ]
        , div [] (List.map (List.map Key.view >> div []) (keys model.keypad))
        ]


maybeText : (a -> String) -> Maybe a -> Html msg
maybeText show value =
    text (value |> Maybe.map show |> Maybe.withDefault "")


{-| Tap a variable to recall it, swipe it left to forget it.
-}
variables : List ( Name, Value ) -> Html Msg
variables =
    List.map variable >> aside []


variable : ( Name, Value ) -> Html Msg
variable ( name, value ) =
    button (swipe { tap = Just (Pressed (Recall name)), left = Pressed (Forget name) })
        (strong [] [ text (Calc.nameToString name ++ " =") ] :: line value)


{-| Top of the stack first; the stylesheet lays it out bottom-up, just above the entry.
-}
stack : List Value -> Html Msg
stack =
    List.map (\value -> li (swipe { deleting | tap = Just (Copy value.number) }) (line value)) >> ol []


{-| A formula and its value
-}
line : Value -> List (Html msg)
line value =
    [ small [] [ text (Format.working value) ], span [] [ text (Format.number value.number) ] ]


{-| Swiping the stack or the entry left is DEL.
-}
deleting : Gesture Msg
deleting =
    { tap = Nothing, left = Delete }


swipe : Gesture Msg -> List (Attribute Msg)
swipe gesture =
    Gesture.events Touched (Lifted gesture)


{-| The keypad, row by row.
-}
keys : Keypad -> List (List (Key Msg))
keys keypad =
    case keypad of
        Numbers ->
            numbers

        Storing ->
            letters


numbers : List (List (Key Msg))
numbers =
    let
        digit n =
            Key.number (String.fromInt n) (Typed (Digit n))

        operator label shortcut op =
            Key.operation label (Pressed (Binary op)) |> Key.shortcut shortcut
    in
    [ [ Key.command "STO" (Show Storing) |> Key.shortcut "="
      , Key.command "UNDO" Undo |> Key.shortcut "⌘z"
      , Key.command "CLR" (Pressed Clear) |> Key.shortcut "Escape"
      , Key.command "SWAP" (Pressed Swap) |> Key.shortcut "\\"
      ]
    , [ digit 7, digit 8, digit 9, operator "÷" "/" Divide ]
    , [ digit 4, digit 5, digit 6, operator "×" "*" Multiply ]
    , [ digit 1, digit 2, digit 3, operator "−" "-" Subtract ]
    , [ digit 0, Key.number "." (Typed Point), Key.number "±" ChangeSign |> Key.shortcut "~", operator "+" "+" Add ]
    , [ Key.command "DEL" Delete |> Key.shortcut "Backspace", Key.operation "ENTER" Enter |> Key.shortcut "Enter" ]
    ]


letters : List (List (Key Msg))
letters =
    let
        letter name =
            Key.number (Calc.nameToString name) (Pressed (Store name))
    in
    [ List.map letter Calc.letters ++ [ Key.command "CANCEL" (Show Numbers) |> Key.shortcut "Escape" ] ]
