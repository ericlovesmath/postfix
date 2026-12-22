module Gesture exposing (Gesture, decide, events)

{-| Taps and left swipes, from where a touch goes down and where it lifts.
-}

import Html exposing (Attribute)
import Html.Events exposing (on)
import Json.Decode as Decode


type alias Gesture msg =
    { tap : Maybe msg, left : msg }


decide : Gesture msg -> Float -> Float -> Maybe msg
decide gesture start end =
    if start - end > 40 then
        Just gesture.left

    else if abs (start - end) < 10 then
        gesture.tap

    else
        Nothing


events : (Float -> msg) -> (Float -> msg) -> List (Attribute msg)
events down up =
    let
        x =
            Decode.field "clientX" Decode.float
    in
    [ on "pointerdown" (Decode.map down x)
    , on "pointerup" (Decode.map up x)
    ]
