module Calc exposing
    ( Calc, empty, stack, variables
    , Name, name, letters, nameToString
    , Instruction(..), Operator(..), run
    , Error(..), errorToString
    )

{-| A tiny RPN machine with named variables.

@docs Calc, empty, stack, variables
@docs Name, name, letters, nameToString
@docs Instruction, Operator, run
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


variables : Calc -> List ( Name, Float )
variables (Calc calc) =
    Dict.toList calc.variables |> List.map (Tuple.mapFirst Name)



-- NAMES


{-| A valid variable name
-}
type Name
    = Name String


name : String -> Maybe Name
name string =
    if isName (String.toList string) then
        Just (Name string)

    else
        Nothing


isName : List Char -> Bool
isName chars =
    case chars of
        first :: rest ->
            Char.isAlpha first && List.all (\char -> Char.isAlphaNum char || char == '_') rest

        [] ->
            False


{-| The names a to z
-}
letters : List Name
letters =
    List.range (Char.toCode 'a') (Char.toCode 'z')
        |> List.map (Char.fromCode >> String.fromChar >> Name)


nameToString : Name -> String
nameToString (Name string) =
    string



-- INSTRUCTIONS


type Instruction
    = Push Float
    | Binary Operator
    | Negate
    | Dup
    | Drop
    | Swap
    | Clear
    | Store Name
    | Recall Name
    | Forget Name


type Operator
    = Add
    | Subtract
    | Multiply
    | Divide


{-| Run instructions in order
-}
run : List Instruction -> Calc -> Result Error Calc
run instructions calc =
    List.foldl (step >> Result.andThen) (Ok calc) instructions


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

        ( Store (Name key), top :: rest ) ->
            Ok (Calc { stack = rest, variables = Dict.insert key top calc.variables })

        ( Recall (Name key), values ) ->
            Dict.get key calc.variables
                |> Result.fromMaybe UndefinedVariable
                |> Result.andThen (push values)

        ( Forget (Name key), _ ) ->
            if Dict.member key calc.variables then
                Ok (Calc { calc | variables = Dict.remove key calc.variables })

            else
                Err UndefinedVariable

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

        Forget _ ->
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



-- ERRORS


type Error
    = StackUnderflow { needed : Int, had : Int }
    | DivisionByZero
    | TooLarge
    | UndefinedVariable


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
