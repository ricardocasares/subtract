module Indent exposing (Edit, comment, tab)


type alias Edit =
    { from : Int
    , to : Int
    , text : String
    , start : Int
    , end : Int
    }


tab : Bool -> { value : String, start : Int, end : Int } -> Edit
tab back selection =
    if not back && selection.start == selection.end then
        { from = selection.start, to = selection.end, text = unit, start = selection.start + String.length unit, end = selection.start + String.length unit }

    else
        rewrite
            (List.map
                (if back then
                    outdent

                 else
                    \line -> unit ++ line
                )
            )
            selection


comment : { value : String, start : Int, end : Int } -> Edit
comment =
    rewrite
        (\lines ->
            let
                filled =
                    List.filter (not << String.isEmpty << String.trim) lines
            in
            if List.isEmpty filled then
                List.map (\line -> line ++ "// ") lines

            else if List.all (String.startsWith "//" << String.trimLeft) filled then
                List.map uncomment lines

            else
                let
                    column =
                        Maybe.withDefault 0 (List.minimum (List.map margin filled))
                in
                List.map
                    (\line ->
                        if String.isEmpty (String.trim line) then
                            line

                        else
                            String.left column line ++ "// " ++ String.dropLeft column line
                    )
                    lines
        )


uncomment : String -> String
uncomment line =
    let
        marker =
            if String.startsWith "// " (String.trimLeft line) then
                3

            else
                2
    in
    String.left (margin line) line ++ String.dropLeft (margin line + marker) line


margin : String -> Int
margin line =
    String.length line - String.length (String.trimLeft line)


rewrite : (List String -> List String) -> { value : String, start : Int, end : Int } -> Edit
rewrite change { value, start, end } =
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
            change lines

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
        String.dropLeft (min (String.length unit) (margin line)) line
