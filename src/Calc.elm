module Calc exposing
    ( Calc, empty, stack, variables
    , Instruction(..), Operator(..), step
    , Error(..), errorToString
    )

{-| A tiny RPN machine with named variables.

@docs Calc, empty, stack, variables
@docs Instruction, Operator, step
@docs Error, errorToString

-}

import Dict exposing (Dict)



-- CALCULATOR


type Calc
    = Calc
        { stack : List Float
        , variables : Dict String Float
        }


empty : Calc
empty =
    Calc { stack = [], variables = Dict.empty }


stack : Calc -> List Float
stack (Calc calc) =
    calc.stack


variables : Calc -> Dict String Float
variables (Calc calc) =
    calc.variables



-- INSTRUCTIONS


type Instruction
    = Push Float
    | Binary Operator
    | Negate
    | Dup
    | Drop
    | Swap
    | Clear
    | Store String
    | Recall String


type Operator
    = Add
    | Subtract
    | Multiply
    | Divide


step : Instruction -> Calc -> Result Error Calc
step instruction (Calc calc) =
    let
        set values =
            Ok (Calc { calc | stack = values })

        push values value =
            if isNaN value || isInfinite value then
                Err TooLarge

            else
                set (value :: values)
    in
    case ( instruction, calc.stack ) of
        ( Push number, values ) ->
            push values number

        ( Binary operator, b :: a :: rest ) ->
            calculate operator a b |> Result.andThen (push rest)

        ( Negate, top :: rest ) ->
            set (negate top :: rest)

        ( Clear, _ ) ->
            set []

        ( Dup, top :: rest ) ->
            set (top :: top :: rest)

        ( Drop, _ :: rest ) ->
            set rest

        ( Swap, b :: a :: rest ) ->
            set (a :: b :: rest)

        ( Store name, top :: rest ) ->
            if isName name then
                Ok (Calc { stack = rest, variables = Dict.insert name top calc.variables })

            else
                Err InvalidName

        ( Recall name, values ) ->
            Dict.get name calc.variables
                |> Result.fromMaybe UndefinedVariable
                |> Result.andThen (push values)

        ( _, values ) ->
            Err (StackUnderflow { needed = arity instruction, had = List.length values })


calculate : Operator -> Float -> Float -> Result Error Float
calculate operator a b =
    case operator of
        Add ->
            Ok (a + b)

        Subtract ->
            Ok (a - b)

        Multiply ->
            Ok (a * b)

        Divide ->
            if b == 0 then
                Err DivisionByZero

            else
                Ok (a / b)


{-| How many values an instruction pops
-}
arity : Instruction -> Int
arity instruction =
    case instruction of
        Push _ ->
            0

        Recall _ ->
            0

        Clear ->
            0

        Negate ->
            1

        Dup ->
            1

        Drop ->
            1

        Store _ ->
            1

        Binary _ ->
            2

        Swap ->
            2


{-| Check for valid identifier
-}
isName : String -> Bool
isName name =
    case String.uncons name of
        Just ( first, rest ) ->
            Char.isAlpha first && String.all (\char -> Char.isAlphaNum char || char == '_') rest

        Nothing ->
            False



-- ERRORS


type Error
    = StackUnderflow { needed : Int, had : Int }
    | DivisionByZero
    | TooLarge
    | UndefinedVariable
    | InvalidName


errorToString : Error -> String
errorToString error =
    case error of
        StackUnderflow { needed, had } ->
            "not enough values: needs " ++ String.fromInt needed ++ ", have " ++ String.fromInt had

        DivisionByZero ->
            "division by zero"

        TooLarge ->
            "number too large"

        UndefinedVariable ->
            "undefined variable"

        InvalidName ->
            "invalid variable name"
