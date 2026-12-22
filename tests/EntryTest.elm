module EntryTest exposing (suite)

import Entry exposing (Entry, Input(..))
import Expect exposing (FloatingPointTolerance(..))
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz, fuzz2, test)


press : Input -> Maybe Entry -> Maybe Entry
press input =
    Entry.add input >> Just


digit : Fuzzer Input
digit =
    Fuzz.map Digit (Fuzz.intRange 0 9)


{-| Any mix of digits, points and sign changes
-}
typed : Fuzzer (Maybe Entry)
typed =
    Fuzz.frequency
        [ ( 4, Fuzz.map press digit )
        , ( 1, Fuzz.constant (press Point) )
        , ( 1, Fuzz.constant (Maybe.map Entry.negate) )
        ]
        |> Fuzz.list
        |> Fuzz.map (List.foldl (<|) Nothing)


suite : Test
suite =
    describe "Entry" [ examples, properties ]


examples : Test
examples =
    let
        shows expected inputs =
            test (Debug.toString inputs) <|
                \_ -> List.foldl press Nothing inputs |> Maybe.map Entry.toString |> Expect.equal (Just expected)
    in
    describe "examples"
        [ shows "42" [ Digit 4, Digit 2 ]
        , shows "0." [ Point ]
        , shows "1.5" [ Digit 1, Point, Point, Digit 5 ]
        ]


properties : Test
properties =
    describe "after anything typed"
        [ fuzz2 typed digit "deleting a typed digit undoes it" <|
            \entry next -> Entry.delete (Entry.add next entry) |> Expect.equal entry
        , fuzz (Fuzz.map (Entry.add Point) typed) "a second point changes nothing" <|
            \entry -> Entry.add Point (Just entry) |> Expect.equal entry
        , fuzz (Fuzz.map2 Entry.add digit typed) "negate negates" <|
            \entry -> Entry.toFloat (Entry.negate entry) |> Expect.within (Absolute 0) (negate (Entry.toFloat entry))
        ]
