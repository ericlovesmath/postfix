module HistoryTest exposing (suite)

import Codec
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
        , fuzz (Fuzz.list Fuzz.int) "loading what was saved gives it back" <|
            \values ->
                let
                    history =
                        List.foldl History.push (History.init 0) values
                in
                Codec.decodeValue (History.codec Codec.int) (Codec.encodeToValue (History.codec Codec.int) history)
                    |> Expect.equal (Ok history)
        , fuzz (Fuzz.intRange 0 300) "keeps at most 100 earlier versions" <|
            \n ->
                List.foldl History.push (History.init 0) (List.range 1 n)
                    |> (\history -> List.foldl (\_ -> History.undo) history (List.range 1 300))
                    |> History.current
                    |> Expect.equal (max 0 (n - 100))
        ]
