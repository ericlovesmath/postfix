module MainTest exposing (suite)

import Calc exposing (Calc, Error(..), Instruction(..), Name, Operator(..))
import Codec
import Entry exposing (Input(..))
import Expect
import Fuzz exposing (Fuzzer)
import History
import Json.Encode as Encode
import Key
import Main exposing (Keypad(..), Model, Msg(..), init, load, shortcuts, update)
import Test exposing (Test, describe, fuzz2, test)


suite : Test
suite =
    describe "Main" [ typed, untyped, errors, variables, undo, gestures, keyboard, loading ]



-- HELPERS


after : List Msg -> Model
after =
    List.foldl (\msg -> update msg >> Tuple.first) init


calc : List Msg -> Calc
calc =
    after >> .calc >> History.current


stack : List Msg -> List Float
stack =
    calc >> Calc.stack >> List.map .number


entry : List Msg -> Maybe String
entry =
    after >> .entry >> Maybe.map Entry.toString


stored : List Msg -> List ( String, Float )
stored =
    calc >> Calc.variables >> List.map (Tuple.mapBoth Calc.nameToString .number)


digit : Int -> Msg
digit =
    Digit >> Typed


x : Name
x =
    case Calc.name "x" of
        Just name ->
            name

        Nothing ->
            Debug.todo "x is a name"



-- TESTS


typed : Test
typed =
    describe "with a number typed"
        [ test "ENTER pushes it" <|
            \_ -> stack [ digit 4, digit 2, Enter ] |> Expect.equal [ 42 ]
        , test "ENTER clears the entry" <|
            \_ -> entry [ digit 4, Enter ] |> Expect.equal Nothing
        , test "DEL deletes the last digit" <|
            \_ -> entry [ digit 4, digit 2, Delete ] |> Expect.equal (Just "4")
        , test "± negates it" <|
            \_ -> entry [ digit 5, ChangeSign ] |> Expect.equal (Just "-5")
        , test "an operator pushes it first" <|
            \_ -> stack [ digit 5, Enter, digit 3, Pressed (Binary Subtract) ] |> Expect.equal [ 2 ]
        ]


untyped : Test
untyped =
    describe "with nothing typed"
        [ test "ENTER duplicates" <|
            \_ -> stack [ digit 5, Enter, Enter ] |> Expect.equal [ 5, 5 ]
        , test "DEL drops" <|
            \_ -> stack [ digit 5, Enter, digit 6, Enter, Delete ] |> Expect.equal [ 5 ]
        , test "± negates" <|
            \_ -> stack [ digit 5, Enter, ChangeSign ] |> Expect.equal [ -5 ]
        ]


errors : Test
errors =
    describe "errors"
        [ test "a failing key shows the error" <|
            \_ -> after [ Pressed Swap ] |> .error |> Expect.equal (Just (StackUnderflow { needed = 2, had = 0 }))
        , test "a failing key keeps the typed number" <|
            \_ -> entry [ digit 5, Pressed Swap ] |> Expect.equal (Just "5")
        , test "typing clears the error" <|
            \_ -> after [ Pressed Swap, digit 1 ] |> .error |> Expect.equal Nothing
        ]


variables : Test
variables =
    let
        storeX =
            [ digit 4, digit 2, Show Storing, Pressed (Store x) ]
    in
    describe "variables"
        [ test "STO, then a letter, stores the typed number" <|
            \_ -> stored storeX |> Expect.equal [ ( "x", 42 ) ]
        , test "storing takes the number off the stack" <|
            \_ -> stack storeX |> Expect.equal []
        , test "a letter goes back to the numbers" <|
            \_ -> after storeX |> .keypad |> Expect.equal Numbers
        , test "CANCEL goes back to the numbers" <|
            \_ -> after [ Show Storing, Show Numbers ] |> .keypad |> Expect.equal Numbers
        , test "tapping a variable recalls it" <|
            \_ -> stack (storeX ++ [ Pressed (Recall x) ]) |> Expect.equal [ 42 ]
        ]


{-| Keys that run the calculator, rather than edit the entry
-}
running : List Msg
running =
    Enter :: List.map Pressed [ Binary Add, Swap, Store x, Recall x, Forget x ]


undo : Test
undo =
    let
        anyKey =
            Fuzz.oneOfValues ([ digit 1, Delete, ChangeSign, Undo ] ++ running)
    in
    describe "undo"
        [ test "UNDO twice goes back two keys" <|
            \_ -> stack [ digit 2, Enter, Enter, Enter, Undo, Undo ] |> Expect.equal [ 2 ]
        , test "UNDO keeps the typed number" <|
            \_ -> entry [ digit 2, Enter, digit 3, Undo ] |> Expect.equal (Just "3")
        , fuzz2 (Fuzz.list anyKey) (Fuzz.oneOfValues running) "UNDO after a key that worked undoes just that key" <|
            \keys next ->
                if (after (keys ++ [ next ])).error == Nothing then
                    calc (keys ++ [ next, Undo ]) |> Expect.equal (calc keys)

                else
                    Expect.pass
        ]


gestures : Test
gestures =
    test "a swipe runs its message" <|
        \_ -> stack [ digit 5, Enter, Touched 100, Lifted { tap = Nothing, left = Delete } 20 ] |> Expect.equal []


keyboard : Test
keyboard =
    let
        typing keys key =
            Key.find (shortcuts (after keys)) key
    in
    describe "keyboard"
        [ test "digits type" <|
            \_ -> typing [] "7" |> Expect.equal (Just (digit 7))
        , test "a key's shortcut presses it" <|
            \_ -> typing [] "*" |> Expect.equal (Just (Pressed (Binary Multiply)))
        , test "while storing, a letter stores" <|
            \_ -> typing [ Show Storing ] "x" |> Expect.equal (Just (Pressed (Store x)))
        , test "while storing, Escape cancels" <|
            \_ -> typing [ Show Storing ] "Escape" |> Expect.equal (Just (Show Numbers))
        , test "a variable's letter recalls it" <|
            \_ -> typing [ digit 1, Show Storing, Pressed (Store x) ] "x" |> Expect.equal (Just (Pressed (Recall x)))
        , test "Shift and a variable's letter forgets it" <|
            \_ -> typing [ digit 1, Show Storing, Pressed (Store x) ] "X" |> Expect.equal (Just (Pressed (Forget x)))
        , test "⌘C copies the top of the stack" <|
            \_ -> typing [ digit 4, Enter, digit 2, Enter ] "⌘c" |> Expect.equal (Just (Copy 2))
        , test "an unset letter does nothing" <|
            \_ -> typing [] "x" |> Expect.equal Nothing
        ]


loading : Test
loading =
    let
        reload keys =
            load (Codec.encodeToValue (History.codec Calc.codec) (after keys).calc)

        storeX =
            [ digit 4, Enter, digit 1, Show Storing, Pressed (Store x) ]
    in
    describe "loading"
        [ test "starts from what was saved" <|
            \_ -> reload storeX |> .calc |> Expect.equal (after storeX).calc
        , test "can still undo what came before" <|
            \_ -> reload [ digit 2, Enter, digit 3, Enter ] |> update Undo |> Tuple.first |> .calc |> History.current |> Calc.stack |> List.map .number |> Expect.equal [ 2 ]
        , test "starts afresh when nothing was saved" <|
            \_ -> load Encode.null |> .calc |> History.current |> Expect.equal Calc.empty
        ]
