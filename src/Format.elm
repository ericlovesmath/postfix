module Format exposing (number, formula, working)

{-| Showing numbers and formulas.

@docs number, formula, working

-}

import Calc exposing (Expr(..), Operator(..), Value)


{-| Show at most 12 significant digits
-}
number : Float -> String
number value =
    let
        places =
            11 - floor (logBase 10 (abs value))

        scale =
            10 ^ toFloat places
    in
    if value == 0 || places < 0 || isInfinite scale then
        String.fromFloat value

    else
        String.fromFloat (toFloat (round (value * scale)) / scale)


{-| A value's formula, or nothing when it only repeats the number
-}
working : Value -> String
working value =
    let
        shown =
            formula value.expr
    in
    if shown == number value.number then
        ""

    else
        shown


{-| With only the brackets it needs
-}
formula : Expr -> String
formula expr =
    case expr of
        Number value ->
            number value

        Variable name ->
            Calc.nameToString name

        Neg inner ->
            "-" ++ operand 3 inner

        Apply operator a b ->
            let
                loosest =
                    precedence expr

                -- a − (b − c) keeps its brackets, a + (b + c) needs none
                rightLoosest =
                    if operator == Subtract || operator == Divide then
                        loosest + 1

                    else
                        loosest
            in
            operand loosest a ++ " " ++ symbol operator ++ " " ++ operand rightLoosest b


{-| Bracketed if it binds looser than `loosest`
-}
operand : Int -> Expr -> String
operand loosest expr =
    if precedence expr < loosest then
        "(" ++ formula expr ++ ")"

    else
        formula expr


{-| Sums 1, products 2, anything else 3
-}
precedence : Expr -> Int
precedence expr =
    case expr of
        Apply Add _ _ ->
            1

        Apply Subtract _ _ ->
            1

        Apply _ _ _ ->
            2

        _ ->
            3


symbol : Operator -> String
symbol operator =
    case operator of
        Add ->
            "+"

        Subtract ->
            "−"

        Multiply ->
            "×"

        Divide ->
            "÷"
