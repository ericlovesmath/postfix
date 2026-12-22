module Calc exposing
    ( Calc, empty, stack, variables
    , Value, Expr(..)
    , Name, name, letters, nameToString
    , Instruction(..), Operator(..), run
    , Error(..), errorToString
    , codec
    )

{-| A tiny RPN machine with named variables, where each value keeps the formula that made it.

@docs Calc, empty, stack, variables
@docs Value, Expr
@docs Name, name, letters, nameToString
@docs Instruction, Operator, run
@docs Error, errorToString
@docs codec

-}

import Codec exposing (Codec)
import Dict exposing (Dict)



-- CALCULATOR


type Calc
    = Calc Internals


type alias Internals =
    { stack : List Value
    , variables : Dict String Value
    }


{-| A number and the formula that made it
-}
type alias Value =
    { number : Float
    , expr : Expr
    }


{-| How a value was worked out
-}
type Expr
    = Number Float
    | Variable Name
    | Neg Expr
    | Apply Operator Expr Expr


empty : Calc
empty =
    Calc { stack = [], variables = Dict.empty }


stack : Calc -> List Value
stack (Calc calc) =
    calc.stack


variables : Calc -> List ( Name, Value )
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
step instruction (Calc before) =
    let
        calc =
            case instruction of
                Store var ->
                    unbind var before

                Forget var ->
                    unbind var before

                _ ->
                    before

        set values =
            Ok (Calc { calc | stack = values })

        push values value =
            if isNaN value.number || isInfinite value.number then
                Err TooLarge

            else
                set (value :: values)

        recalled var =
            Dict.get (nameToString var) calc.variables
    in
    case ( instruction, calc.stack ) of
        ( Push number, values ) ->
            push values (Value number (Number number))

        ( Binary operator, b :: a :: rest ) ->
            calculate operator a b |> Result.andThen (push rest)

        ( Negate, top :: rest ) ->
            set (Value (negate top.number) (Neg top.expr) :: rest)

        ( Clear, _ ) ->
            set []

        ( Dup, top :: rest ) ->
            set (top :: top :: rest)

        ( Drop, _ :: rest ) ->
            set rest

        ( Swap, b :: a :: rest ) ->
            set (a :: b :: rest)

        ( Store var, top :: rest ) ->
            Ok (Calc { stack = rest, variables = Dict.insert (nameToString var) top calc.variables })

        ( Recall var, values ) ->
            recalled var
                |> Result.fromMaybe UndefinedVariable
                |> Result.andThen (\value -> set ({ value | expr = Variable var } :: values))

        ( Forget var, _ ) ->
            recalled var
                |> Result.fromMaybe UndefinedVariable
                |> Result.map (\_ -> Calc { calc | variables = Dict.remove (nameToString var) calc.variables })

        ( _, values ) ->
            Err (StackUnderflow { needed = arity instruction, had = List.length values })


{-| Before a variable changes, write its value into every formula that uses it, so none go stale
-}
unbind : Name -> Internals -> Internals
unbind var calc =
    case Dict.get (nameToString var) calc.variables of
        Just old ->
            let
                fix value =
                    { value | expr = substitute var old.number value.expr }
            in
            { stack = List.map fix calc.stack, variables = Dict.map (always fix) calc.variables }

        Nothing ->
            calc


substitute : Name -> Float -> Expr -> Expr
substitute var number =
    let
        go expr =
            case expr of
                Variable other ->
                    if other == var then
                        Number number

                    else
                        expr

                Number _ ->
                    expr

                Neg inner ->
                    Neg (go inner)

                Apply operator a b ->
                    Apply operator (go a) (go b)
    in
    go


calculate : Operator -> Value -> Value -> Result Error Value
calculate operator a b =
    let
        result number =
            Ok (Value number (Apply operator a.expr b.expr))
    in
    case operator of
        Add ->
            result (a.number + b.number)

        Subtract ->
            result (a.number - b.number)

        Multiply ->
            result (a.number * b.number)

        Divide ->
            if b.number == 0 then
                Err DivisionByZero

            else
                result (a.number / b.number)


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


codec : Codec Calc
codec =
    Codec.object (\values vars -> Calc { stack = values, variables = vars })
        |> Codec.field "stack" stack (Codec.list valueCodec)
        |> Codec.field "variables" (\(Calc calc) -> calc.variables) (Codec.dict valueCodec)
        |> Codec.buildObject


valueCodec : Codec Value
valueCodec =
    Codec.object Value
        |> Codec.field "number" .number Codec.float
        |> Codec.field "expr" .expr exprCodec
        |> Codec.buildObject


exprCodec : Codec Expr
exprCodec =
    Codec.recursive
        (\expr ->
            Codec.custom
                (\number variable neg apply value ->
                    case value of
                        Number n ->
                            number n

                        Variable var ->
                            variable var

                        Neg inner ->
                            neg inner

                        Apply operator a b ->
                            apply operator a b
                )
                |> Codec.variant1 "Number" Number Codec.float
                |> Codec.variant1 "Variable" Variable nameCodec
                |> Codec.variant1 "Neg" Neg expr
                |> Codec.variant3 "Apply" Apply operatorCodec expr expr
                |> Codec.buildCustom
        )


nameCodec : Codec Name
nameCodec =
    Codec.andThen (name >> Maybe.map Codec.succeed >> Maybe.withDefault (Codec.fail "invalid name")) nameToString Codec.string


operatorCodec : Codec Operator
operatorCodec =
    Codec.custom
        (\add subtract multiply divide value ->
            case value of
                Add ->
                    add

                Subtract ->
                    subtract

                Multiply ->
                    multiply

                Divide ->
                    divide
        )
        |> Codec.variant0 "Add" Add
        |> Codec.variant0 "Subtract" Subtract
        |> Codec.variant0 "Multiply" Multiply
        |> Codec.variant0 "Divide" Divide
        |> Codec.buildCustom
