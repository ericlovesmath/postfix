module Key exposing (Key, command, find, number, onKeyDown, operation, shortcut, shortcutFor, view)

{-| Keypad keys, classed by role for the stylesheet to colour, each with the
keyboard key that presses it.
-}

import Browser.Events
import Html exposing (Html, button, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Json.Decode as Decode


type alias Key msg =
    { role : Role
    , label : String
    , shortcut : String
    , msg : msg
    }


type Role
    = Number
    | Operation
    | Command


number : String -> msg -> Key msg
number =
    key Number


operation : String -> msg -> Key msg
operation =
    key Operation


command : String -> msg -> Key msg
command =
    key Command


{-| By default a key is typed as its label.
-}
key : Role -> String -> msg -> Key msg
key role label =
    Key role label label


shortcut : String -> Key msg -> Key msg
shortcut name k =
    { k | shortcut = name }


shortcutFor : Key msg -> ( String, msg )
shortcutFor k =
    ( k.shortcut, k.msg )


{-| Typing a shortcut sends its message. Ctrl and ⌘ are both written ⌘, as in "⌘z".
-}
onKeyDown : List ( String, msg ) -> Sub msg
onKeyDown shortcuts =
    Browser.Events.onKeyDown
        (Decode.map3 typed (Decode.field "key" Decode.string) (Decode.field "ctrlKey" Decode.bool) (Decode.field "metaKey" Decode.bool)
            |> Decode.andThen (find shortcuts >> Maybe.map Decode.succeed >> Maybe.withDefault (Decode.fail "no shortcut"))
        )


typed : String -> Bool -> Bool -> String
typed name ctrl meta =
    if ctrl || meta then
        "⌘" ++ name

    else
        name


find : List ( String, msg ) -> String -> Maybe msg
find shortcuts name =
    case List.filter (Tuple.first >> (==) name) shortcuts of
        ( _, msg ) :: _ ->
            Just msg

        [] ->
            Nothing


view : Key msg -> Html msg
view k =
    button [ class (roleToString k.role), onClick k.msg ] [ text k.label ]


roleToString : Role -> String
roleToString role =
    case role of
        Number ->
            "number"

        Operation ->
            "operation"

        Command ->
            "command"
