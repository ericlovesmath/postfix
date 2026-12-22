module CalcTest exposing (suite)

import Calc exposing (Calc, Error(..), Expr(..), Instruction(..), Name, Operator(..), Value)
import Codec
import Dict exposing (Dict)
import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz, fuzz2, test)


suite : Test
suite =
    describe "Calc" [ examples, errors, names, formulas, properties, saving ]



-- HELPERS


run : List Instruction -> Result Error Calc
run instructions =
    Calc.run instructions Calc.empty


stackOf : (Value -> a) -> List Instruction -> Result Error (List a)
stackOf part =
    run >> Result.map (Calc.stack >> List.map part)


variablesOf : (Value -> a) -> List Instruction -> Result Error (Dict String a)
variablesOf part =
    run >> Result.map (Calc.variables >> List.map (Tuple.mapBoth Calc.nameToString part) >> Dict.fromList)


stack : List Instruction -> Result Error (List Float)
stack =
    stackOf .number


variables : List Instruction -> Result Error (Dict String Float)
variables =
    variablesOf .number


{-| Test programs only use valid names.
-}
name : String -> Name
name string =
    case Calc.name string of
        Just valid ->
            valid

        Nothing ->
            Debug.todo ("invalid name " ++ string)


store : String -> Instruction
store =
    name >> Store


recall : String -> Instruction
recall =
    name >> Recall


forget : String -> Instruction
forget =
    name >> Forget


var : String -> Expr
var =
    name >> Variable


gives : List Float -> List Instruction -> Test
gives expected instructions =
    test (Debug.toString instructions) <|
        \_ -> stack instructions |> Expect.equal (Ok expected)


fails : Error -> List Instruction -> Test
fails error instructions =
    test (Debug.toString instructions) <|
        \_ -> stack instructions |> Expect.equal (Err error)



-- EXAMPLES


examples : Test
examples =
    describe "examples"
        [ gives [ 3, 2, 1 ] [ Push 1, Push 2, Push 3 ]
        , gives [ 7 ] [ Push 3, Push 4, Binary Add ]
        , gives [ 3 ] [ Push 5, Push 2, Binary Subtract ]
        , gives [ 42 ] [ Push 6, Push 7, Binary Multiply ]
        , gives [ 0.25 ] [ Push 1, Push 4, Binary Divide ]
        , gives [ -5 ] [ Push 5, Negate ]
        , gives [ 5, 5 ] [ Push 5, Dup ]
        , gives [ 1 ] [ Push 1, Push 2, Drop ]
        , gives [ 1, 2 ] [ Push 1, Push 2, Swap ]
        , gives [] [ Push 1, Push 2, Clear ]
        , gives [ 5 ] [ Push 5, store "x", Push 1, Clear, recall "x" ]
        , gives [ 25 ] [ Push 5, store "x", recall "x", recall "x", Binary Multiply ]
        , gives [ 2 ] [ Push 1, store "x", Push 2, store "x", recall "x" ]
        ]


errors : Test
errors =
    describe "errors"
        [ fails (StackUnderflow { needed = 2, had = 0 }) [ Binary Add ]
        , fails (StackUnderflow { needed = 2, had = 1 }) [ Push 1, Swap ]
        , fails (StackUnderflow { needed = 1, had = 0 }) [ Negate ]
        , fails (StackUnderflow { needed = 1, had = 0 }) [ Dup ]
        , fails (StackUnderflow { needed = 1, had = 0 }) [ Drop ]
        , fails (StackUnderflow { needed = 1, had = 0 }) [ store "x" ]
        , fails DivisionByZero [ Push 1, Push 0, Binary Divide ]
        , fails DivisionByZero [ Push 0, Push 0, Binary Divide ]
        , fails TooLarge [ Push 1.0e300, Push 1.0e300, Binary Multiply ]
        , fails TooLarge [ Push 1.0e300, Push 1.0e-300, Binary Divide ]
        , fails TooLarge [ Push (1 / 0) ]
        , fails TooLarge [ Push (0 / 0) ]
        , fails UndefinedVariable [ recall "x" ]
        , fails UndefinedVariable [ Push 1, store "x", forget "x", recall "x" ]
        , fails UndefinedVariable [ forget "x" ]
        ]



-- NAMES


names : Test
names =
    let
        valid string =
            test (Debug.toString string) <|
                \_ -> Calc.name string |> Maybe.map Calc.nameToString |> Expect.equal (Just string)

        invalid string =
            test (Debug.toString string) <|
                \_ -> Calc.name string |> Expect.equal Nothing
    in
    describe "names"
        [ valid "x"
        , valid "rate_2"
        , invalid ""
        , invalid "3x"
        , invalid "a b"
        , invalid "_x"
        , test "letters are a to z, all valid" <|
            \_ ->
                Calc.letters
                    |> List.filterMap (Calc.nameToString >> Calc.name)
                    |> List.map Calc.nameToString
                    |> String.concat
                    |> Expect.equal "abcdefghijklmnopqrstuvwxyz"
        ]



-- FORMULAS


formulas : Test
formulas =
    let
        makes expected instructions =
            test (Debug.toString instructions) <|
                \_ -> stackOf .expr instructions |> Expect.equal (Ok expected)

        defines key expected instructions =
            test (key ++ " from " ++ Debug.toString instructions) <|
                \_ -> variablesOf .expr instructions |> Result.map (Dict.get key) |> Expect.equal (Ok (Just expected))

        x5 =
            [ Push 5, store "x" ]

        y =
            x5 ++ [ recall "x", Push 2, Binary Multiply, store "y" ]
    in
    describe "formulas"
        [ makes [ Number 5 ] [ Push 5 ]
        , makes [ Neg (Number 5) ] [ Push 5, Negate ]
        , makes [ Apply Subtract (Number 5) (Number 2) ] [ Push 5, Push 2, Binary Subtract ]
        , makes [ Number 5, Number 2 ] [ Push 5, Push 2, Swap ]
        , makes [ var "x" ] (x5 ++ [ recall "x" ])
        , defines "y" (Apply Multiply (var "x") (Number 2)) y
        , describe "a variable that changes is replaced by its old value"
            [ makes [ Number 5 ] (x5 ++ [ recall "x", Push 6, store "x" ])
            , makes [ Number 5 ] (x5 ++ [ recall "x", forget "x" ])
            , defines "y" (Apply Multiply (Number 5) (Number 2)) (y ++ [ Push 6, store "x" ])
            , defines "x" (Apply Add (Number 5) (Number 1)) (x5 ++ [ recall "x", Push 1, Binary Add, store "x" ])
            ]
        ]


evaluate : Dict String Float -> Expr -> Maybe Float
evaluate env expr =
    case expr of
        Number value ->
            Just value

        Variable n ->
            Dict.get (Calc.nameToString n) env

        Neg inner ->
            Maybe.map negate (evaluate env inner)

        Apply operator a b ->
            Maybe.map2 (operate operator) (evaluate env a) (evaluate env b)


operate : Operator -> Float -> Float -> Float
operate operator =
    case operator of
        Add ->
            (+)

        Subtract ->
            (-)

        Multiply ->
            (*)

        Divide ->
            (/)



-- PROPERTIES


{-| Random programs, mostly pushes so that many of them succeed
-}
program : Fuzzer (List Instruction)
program =
    Fuzz.list <|
        Fuzz.frequency
            [ ( 2, Fuzz.map Push Fuzz.niceFloat )
            , ( 1, Fuzz.oneOfValues [ Binary Add, Binary Subtract, Binary Multiply, Binary Divide ] )
            , ( 1, Fuzz.oneOfValues [ Negate, Dup, Drop, Swap, store "x", recall "x", forget "x", store "y", recall "y" ] )
            ]


{-| After program `p`, instructions `a` and `b` leave the same stack.
-}
sameStack : List Instruction -> List Instruction -> List Instruction -> Expectation
sameStack p a b =
    stack (p ++ a) |> Expect.equal (stack (p ++ b))


properties : Test
properties =
    describe "after any program"
        [ fuzz program "the stack only holds finite numbers" <|
            \p ->
                stack p
                    |> Result.withDefault []
                    |> List.filter (\v -> isNaN v || isInfinite v)
                    |> Expect.equal []
        , fuzz2 program Fuzz.niceFloat "a value underneath is left alone" <|
            \p x ->
                case stack p of
                    Ok values ->
                        stack (Push x :: p) |> Expect.equal (Ok (values ++ [ x ]))

                    Err _ ->
                        Expect.pass
        , fuzz2 program Fuzz.niceFloat "storing x sets x and nothing else" <|
            \p x ->
                variables (p ++ [ Push x, store "x" ])
                    |> Expect.equal (variables p |> Result.map (Dict.insert "x" x))
        , fuzz2 program Fuzz.niceFloat "storing then forgetting x removes x and nothing else" <|
            \p x ->
                variables (p ++ [ Push x, store "x", forget "x" ])
                    |> Expect.equal (variables p |> Result.map (Dict.remove "x"))
        , fuzz program "no formula goes stale: each works out to its value with the variables as they are" <|
            \p ->
                case ( run p, variables p ) of
                    ( Ok calc, Ok env ) ->
                        let
                            values =
                                Calc.stack calc ++ List.map Tuple.second (Calc.variables calc)
                        in
                        List.map (.expr >> evaluate env) values
                            |> Expect.equal (List.map (.number >> Just) values)

                    _ ->
                        Expect.pass
        , fuzz2 program Fuzz.niceFloat "pushing then storing leaves the stack alone" <|
            \p x -> sameStack p [ Push x, store "x" ] []
        , fuzz2 program Fuzz.niceFloat "recalling gives back what was stored" <|
            \p x -> sameStack p [ Push x, store "v", recall "v" ] [ Push x ]
        ]


saving : Test
saving =
    let
        reload calc =
            Codec.decodeValue Calc.codec (Codec.encodeToValue Calc.codec calc)
    in
    fuzz program "loading what was saved gives it back" <|
        \p ->
            run p
                |> Result.map (\calc -> reload calc |> Expect.equal (Ok calc))
                |> Result.withDefault Expect.pass
