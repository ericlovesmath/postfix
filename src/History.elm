module History exposing (History, current, init, push, undo)

{-| A value and its earlier versions, to undo back through.
-}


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
    History value (old :: older)


undo : History a -> History a
undo history =
    case history of
        History _ (previous :: older) ->
            History previous older

        History _ [] ->
            history
