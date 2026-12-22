module HistoryTest exposing (suite)

import Expect
import Fuzz
import History
import Test exposing (Test, describe, fuzz, fuzz2)


suite : Test
suite =
    describe "History"
        [ fuzz2 Fuzz.int Fuzz.int "undo after push goes back" <|
            \a b -> History.init a |> History.push b |> History.undo |> History.current |> Expect.equal a
        , fuzz Fuzz.int "undo with nothing to undo changes nothing" <|
            \a -> History.init a |> History.undo |> Expect.equal (History.init a)
        ]
