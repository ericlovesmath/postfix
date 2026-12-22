module Key exposing (command, number, operation)

{-| Keypad buttons, classed by role for the stylesheet to colour.
-}

import Html exposing (Html, button, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


type Role
    = Number
    | Operation
    | Command


number : String -> msg -> Html msg
number =
    key Number


operation : String -> msg -> Html msg
operation =
    key Operation


command : String -> msg -> Html msg
command =
    key Command


key : Role -> String -> msg -> Html msg
key role label msg =
    button [ class (roleToString role), onClick msg ] [ text label ]


roleToString : Role -> String
roleToString role =
    case role of
        Number ->
            "number"

        Operation ->
            "operation"

        Command ->
            "command"
