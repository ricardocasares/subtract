module Cursor exposing (Input(..), Range, Spread, edit, next, position, same, word)

import Regex


type alias Range =
    { start : Int
    , end : Int
    }


type Input
    = Insert String
    | Backspace
    | Delete


{-| Replacing `from` to `to` by `text` leaves `code`, with a caret where every cursor was.
-}
type alias Spread =
    { from : Int
    , to : Int
    , text : String
    , code : String
    , primary : Range
    , others : List Range
    }


position : Int -> String -> { line : Int, column : Int }
position caret code =
    let
        above =
            String.split "\n" (String.left caret code)
    in
    { line = List.length above
    , column = 1 + List.length (String.toList (String.concat (List.drop (List.length above - 1) above)))
    }


word : Int -> String -> Maybe Range
word caret code =
    List.head (List.filter (\{ start, end } -> start <= caret && caret <= end) (words code))


{-| The occurrence to select after the `primary` one, starting over from the top after the
last. A selected whole word only matches whole words.
-}
next : String -> Range -> List Range -> Maybe Range
next code primary others =
    let
        needle =
            String.slice primary.start primary.end code

        whole =
            words code

        free =
            (if List.member primary whole then
                List.filter (\{ start, end } -> String.slice start end code == needle) whole

             else
                List.map (\start -> { start = start, end = start + String.length needle }) (String.indexes needle code)
            )
                |> List.filter (\{ start, end } -> List.all (\taken -> end <= taken.start || taken.end <= start) (primary :: others))
    in
    List.head (List.filter (\{ start } -> start >= primary.end) free ++ free)


same : String -> Range -> List Range
same code range =
    List.filter (\{ start, end } -> String.slice start end code == String.slice range.start range.end code) (words code)


{-| What a key does at every cursor, as one edit of `code`.
-}
edit : Input -> String -> Range -> List Range -> Spread
edit input code primary others =
    let
        made =
            List.foldl
                (\( main, range ) done ->
                    let
                        ( start, end, text ) =
                            case ( input, range.start == range.end ) of
                                ( Insert typed, _ ) ->
                                    ( range.start, range.end, typed )

                                ( Backspace, True ) ->
                                    ( range.start - 1, range.end, "" )

                                ( Delete, True ) ->
                                    ( range.start, range.end + 1, "" )

                                ( Backspace, False ) ->
                                    ( range.start, range.end, "" )

                                ( Delete, False ) ->
                                    ( range.start, range.end, "" )

                        from =
                            max done.upto start

                        written =
                            done.code ++ String.slice done.upto from code ++ text

                        caret =
                            { start = String.length written, end = String.length written }
                    in
                    { code = written
                    , upto = max from (min (String.length code) end)
                    , first = Just (Maybe.withDefault from done.first)
                    , primary =
                        if main then
                            caret

                        else
                            done.primary
                    , carets = caret :: done.carets
                    }
                )
                { code = "", upto = 0, first = Nothing, primary = primary, carets = [] }
                (List.sortBy (Tuple.second >> .start) (( True, primary ) :: List.map (Tuple.pair False) others))

        result =
            made.code ++ String.dropLeft made.upto code

        low =
            Maybe.withDefault made.upto made.first
    in
    { from = low
    , to = made.upto
    , text = String.slice low (String.length result - (String.length code - made.upto)) result
    , code = result
    , primary = made.primary
    , others =
        List.foldl
            (\caret kept ->
                if caret == made.primary || List.member caret kept then
                    kept

                else
                    caret :: kept
            )
            []
            made.carets
    }


words : String -> List Range
words code =
    List.map (\{ index, match } -> { start = index, end = index + String.length match })
        (Regex.find (Maybe.withDefault Regex.never (Regex.fromString "\\w+")) code)
