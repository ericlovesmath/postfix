module FormatTest exposing (suite)

import Calc exposing (Expr(..), Operator(..), Value)
import Expect exposing (FloatingPointTolerance(..))
import Format
import Fuzz
import Test exposing (Test, describe, fuzz, test)


suite : Test
suite =
    describe "Format" [ numbers, formulas, working ]



-- NUMBERS


numbers : Test
numbers =
    let
        shows expected value =
            test (String.fromFloat value) <|
                \_ -> Format.number value |> Expect.equal expected
    in
    describe "number"
        [ shows "0" 0
        , shows "-1.5" -1.5
        , shows "0.3" (0.1 + 0.2)
        , shows "4.28571428571" (30 / 7)
        , shows "123456789012345" 123456789012345
        , shows "1.23456789012e-7" 1.23456789012e-7
        , shows "1e+21" 1.0e21
        , fuzz Fuzz.niceFloat "shows nearly the same number" <|
            \x ->
                case String.toFloat (Format.number x) of
                    Just shown ->
                        shown |> Expect.within (Relative 1.0e-11) x

                    Nothing ->
                        Expect.fail "not a number"
        , fuzz Fuzz.int "never rounds a whole number" <|
            \n -> Format.number (toFloat n) |> Expect.equal (String.fromInt n)
        ]



-- FORMULAS


var : String -> Expr
var string =
    case Calc.name string of
        Just name ->
            Variable name

        Nothing ->
            Debug.todo ("invalid name " ++ string)


b : Expr
b =
    var "b"


t : Expr
t =
    var "t"


one : Expr
one =
    Number 1


formulas : Test
formulas =
    let
        shows expected expr =
            test expected <|
                \_ -> Format.formula expr |> Expect.equal expected
    in
    describe "formula"
        [ shows "b" b
        , shows "-1" (Number -1)
        , shows "b + t + 1" (Apply Add (Apply Add b t) one)
        , test "a sum on the right of a sum needs no brackets" <|
            \_ -> Format.formula (Apply Add b (Apply Add t one)) |> Expect.equal "b + t + 1"
        , shows "b − t − 1" (Apply Subtract (Apply Subtract b t) one)
        , shows "b − (t − 1)" (Apply Subtract b (Apply Subtract t one))
        , shows "b + b × t" (Apply Add b (Apply Multiply b t))
        , shows "b × (1 + t)" (Apply Multiply b (Apply Add one t))
        , shows "(b + t) ÷ 1" (Apply Divide (Apply Add b t) one)
        , shows "b ÷ (t × 1)" (Apply Divide b (Apply Multiply t one))
        , shows "b − -1" (Apply Subtract b (Number -1))
        , shows "-b" (Neg b)
        , shows "-(b + 1)" (Neg (Apply Add b one))
        ]


working : Test
working =
    let
        shows expected value =
            test (Debug.toString value) <|
                \_ -> Format.working value |> Expect.equal expected
    in
    describe "working, left out when it only repeats the number"
        [ shows "" (Value 5 (Number 5))
        , shows "" (Value -5 (Neg (Number 5)))
        , shows "b × t" (Value 12.6 (Apply Multiply b t))
        ]
