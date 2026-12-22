module EntryTest exposing (suite)

import Entry exposing (Entry, Input(..))
import Expect exposing (FloatingPointTolerance(..))
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz, fuzz2, test)


suite : Test
suite =
    describe "Entry" [ examples, properties ]


typing : List Input -> Maybe Entry
typing =
    List.foldl (\input -> Entry.add input >> Just) Nothing



-- EXAMPLES


examples : Test
examples =
    let
        shows expected inputs =
            test (Debug.toString inputs) <|
                \_ -> typing inputs |> Maybe.map Entry.toString |> Expect.equal (Just expected)
    in
    describe "examples"
        [ shows "42" [ Digit 4, Digit 2 ]
        , shows "0." [ Point ]
        , shows "1.5" [ Digit 1, Point, Point, Digit 5 ]
        ]



-- PROPERTIES


digit : Fuzzer Input
digit =
    Fuzz.map Digit (Fuzz.intRange 0 9)


typed : Fuzzer (Maybe Entry)
typed =
    Fuzz.map2
        (\inputs negative ->
            if negative then
                Maybe.map Entry.negate (typing inputs)

            else
                typing inputs
        )
        (Fuzz.list (Fuzz.frequency [ ( 4, digit ), ( 1, Fuzz.constant Point ) ]))
        Fuzz.bool


properties : Test
properties =
    describe "after anything typed"
        [ fuzz2 typed digit "deleting a typed digit undoes it" <|
            \entry d -> Entry.delete (Entry.add d entry) |> Expect.equal entry
        , fuzz (Fuzz.map (Entry.add Point) typed) "a second point changes nothing" <|
            \entry -> Entry.add Point (Just entry) |> Expect.equal entry
        , fuzz (Fuzz.map2 Entry.add digit typed) "negate negates" <|
            \entry -> Entry.toFloat (Entry.negate entry) |> Expect.within (Absolute 0) (negate (Entry.toFloat entry))
        ]
