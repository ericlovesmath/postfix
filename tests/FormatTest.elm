module FormatTest exposing (suite)

import Expect exposing (FloatingPointTolerance(..))
import Format
import Fuzz
import Test exposing (Test, describe, fuzz, test)


suite : Test
suite =
    describe "Format.number" [ examples, properties ]



-- EXAMPLES


examples : Test
examples =
    let
        shows expected value =
            test (String.fromFloat value) <|
                \_ -> Format.number value |> Expect.equal expected
    in
    describe "examples"
        [ shows "0" 0
        , shows "-1.5" -1.5
        , shows "0.3" (0.1 + 0.2)
        , shows "4.28571428571" (30 / 7)
        , shows "123456789012345" 123456789012345
        , shows "1.23456789012e-7" 1.23456789012e-7
        , shows "1e+21" 1.0e21
        ]



-- PROPERTIES


properties : Test
properties =
    describe "properties"
        [ fuzz Fuzz.niceFloat "shows nearly the same number" <|
            \x ->
                case String.toFloat (Format.number x) of
                    Just shown ->
                        shown |> Expect.within (Relative 1.0e-11) x

                    Nothing ->
                        Expect.fail "not a number"
        , fuzz Fuzz.int "never rounds a whole number" <|
            \n -> Format.number (toFloat n) |> Expect.equal (String.fromInt n)
        ]
