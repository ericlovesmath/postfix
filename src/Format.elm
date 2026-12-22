module Format exposing (number)

{-| Showing numbers.

@docs number

-}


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
