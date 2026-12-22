module GestureTest exposing (suite)

import Expect
import Gesture
import Test exposing (Test, describe, test)


suite : Test
suite =
    let
        touch start end =
            Gesture.decide { tap = Just "tap", left = "left" } start end
    in
    describe "Gesture.decide"
        [ test "a swipe left swipes" <|
            \_ -> touch 100 20 |> Expect.equal (Just "left")
        , test "a touch that stays put taps" <|
            \_ -> touch 100 105 |> Expect.equal (Just "tap")
        , test "a short drag does nothing" <|
            \_ -> touch 100 75 |> Expect.equal Nothing
        , test "a swipe right does nothing" <|
            \_ -> touch 20 100 |> Expect.equal Nothing
        ]
