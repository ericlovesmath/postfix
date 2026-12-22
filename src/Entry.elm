module Entry exposing
    ( Entry, Input(..), add, delete, negate
    , toFloat, toString
    )

{-| The number being typed.

@docs Entry, Input, add, delete, negate
@docs toFloat, toString

-}


{-| `-12.5` is `{ negative = True, digits = "12.5" }`
-}
type Entry
    = Entry { negative : Bool, digits : String }


{-| `Digit` takes 0 to 9.
-}
type Input
    = Digit Int
    | Point


add : Input -> Maybe Entry -> Entry
add input entry =
    let
        (Entry { negative, digits }) =
            Maybe.withDefault (Entry { negative = False, digits = "" }) entry

        append text =
            Entry { negative = negative, digits = digits ++ text }
    in
    case input of
        Digit digit ->
            append (String.fromInt digit)

        Point ->
            if String.contains "." digits then
                append ""

            else if digits == "" then
                append "0."

            else
                append "."


{-| Undo the last digit or point; `Nothing` once nothing is left.
-}
delete : Entry -> Maybe Entry
delete (Entry entry) =
    case String.dropRight 1 entry.digits of
        "" ->
            Nothing

        digits ->
            Just (Entry { entry | digits = digits })


negate : Entry -> Entry
negate (Entry entry) =
    Entry { entry | negative = not entry.negative }


toFloat : Entry -> Float
toFloat =
    toString >> String.toFloat >> Maybe.withDefault 0


toString : Entry -> String
toString (Entry { negative, digits }) =
    if negative then
        "-" ++ digits

    else
        digits
