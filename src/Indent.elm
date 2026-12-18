module Indent exposing (Edit, tab)


type alias Edit =
    { from : Int
    , to : Int
    , text : String
    , start : Int
    , end : Int
    }


tab : Bool -> { value : String, start : Int, end : Int } -> Edit
tab back { value, start, end } =
    if not back && start == end then
        { from = start, to = end, text = unit, start = start + String.length unit, end = start + String.length unit }

    else
        let
            last =
                if end > start && String.slice (end - 1) end value == "\n" then
                    end - 1

                else
                    end

            from =
                String.indexes "\n" (String.left start value)
                    |> List.maximum
                    |> Maybe.map ((+) 1)
                    |> Maybe.withDefault 0

            to =
                String.indexes "\n" (String.dropLeft last value)
                    |> List.head
                    |> Maybe.map ((+) last)
                    |> Maybe.withDefault (String.length value)

            lines =
                String.split "\n" (String.slice from to value)

            shifted =
                List.map
                    (if back then
                        outdent

                     else
                        (++) unit
                    )
                    lines

            text =
                String.join "\n" shifted

            first =
                Maybe.withDefault 0 (Maybe.map2 (\after before -> String.length after - String.length before) (List.head shifted) (List.head lines))

            moved =
                max from (start + first)
        in
        { from = from
        , to = to
        , text = text
        , start = moved
        , end =
            if start == end then
                moved

            else
                max moved (end + String.length text - (to - from))
        }


unit : String
unit =
    "    "


outdent : String -> String
outdent line =
    if String.startsWith "\t" line then
        String.dropLeft 1 line

    else
        String.dropLeft (min (String.length unit) (String.length line - String.length (String.trimLeft line))) line
