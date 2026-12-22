module History exposing (History, codec, current, init, push, undo)

{-| A value and up to 100 earlier versions, to undo back through.
-}

import Codec exposing (Codec)


type History a
    = History a (List a)


init : a -> History a
init value =
    History value []


current : History a -> a
current (History value _) =
    value


push : a -> History a -> History a
push value (History old older) =
    History value (List.take 100 (old :: older))


undo : History a -> History a
undo history =
    case history of
        History _ (previous :: older) ->
            History previous older

        History _ [] ->
            history


codec : Codec a -> Codec (History a)
codec value =
    Codec.object History
        |> Codec.field "current" current value
        |> Codec.field "older" (\(History _ older) -> older) (Codec.list value)
        |> Codec.buildObject
