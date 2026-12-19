module CursorTest exposing (suite)

import Cursor
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Cursor"
        [ describe "position"
            [ test "the start of the code is line 1, column 1" <|
                \_ ->
                    Cursor.position 0 "ab"
                        |> Expect.equal { line = 1, column = 1 }
            , test "the end of a line is still on it" <|
                \_ ->
                    Cursor.position 2 "ab\ncd"
                        |> Expect.equal { line = 1, column = 3 }
            , test "after a line break starts the next line" <|
                \_ ->
                    Cursor.position 3 "ab\ncd"
                        |> Expect.equal { line = 2, column = 1 }
            , test "an emoji is one column" <|
                \_ ->
                    Cursor.position 2 "🎥"
                        |> Expect.equal { line = 1, column = 2 }
            ]
        , describe "word"
            [ test "the word the caret is in" <|
                \_ ->
                    Cursor.word 6 "let spread = 1;"
                        |> Expect.equal (Just { start = 4, end = 10 })
            , test "the word the caret is at the end of" <|
                \_ ->
                    Cursor.word 3 "let spread"
                        |> Expect.equal (Just { start = 0, end = 3 })
            , test "nothing between two symbols" <|
                \_ ->
                    Cursor.word 2 "a + b"
                        |> Expect.equal Nothing
            ]
        , describe "next"
            [ test "a selected word finds its next whole occurrence" <|
                \_ ->
                    Cursor.next "c + cos(c)" { start = 0, end = 1 } []
                        |> Expect.equal (Just { start = 8, end = 9 })
            , test "part of a word finds it inside other words" <|
                \_ ->
                    Cursor.next "vec2f(vec3f)" { start = 0, end = 3 } []
                        |> Expect.equal (Just { start = 6, end = 9 })
            , test "after the last occurrence it wraps to the first one that is free" <|
                \_ ->
                    Cursor.next "a a a a" { start = 6, end = 7 } [ { start = 4, end = 5 }, { start = 0, end = 1 } ]
                        |> Expect.equal (Just { start = 2, end = 3 })
            , test "nothing once every occurrence is taken" <|
                \_ ->
                    Cursor.next "a b a" { start = 0, end = 1 } [ { start = 4, end = 5 } ]
                        |> Expect.equal Nothing
            , test "an occurrence that overlaps the selection is not one" <|
                \_ ->
                    Cursor.next "+++" { start = 1, end = 3 } []
                        |> Expect.equal Nothing
            ]
        , describe "same"
            [ test "every whole word spelled like the one given" <|
                \_ ->
                    Cursor.same "c + cos(c)" { start = 8, end = 9 }
                        |> Expect.equal [ { start = 0, end = 1 }, { start = 8, end = 9 } ]
            ]
        , describe "edit"
            [ test "typing replaces every selection" <|
                \_ ->
                    Cursor.edit (Cursor.Insert "x") "ab ab ab" { start = 3, end = 5 } [ { start = 0, end = 2 } ]
                        |> Expect.equal
                            { from = 0
                            , to = 5
                            , text = "x x"
                            , code = "x x ab"
                            , primary = { start = 3, end = 3 }
                            , others = [ { start = 1, end = 1 } ]
                            }
            , test "a backspace deletes before every caret" <|
                \_ ->
                    Cursor.edit Cursor.Backspace "x x ab" { start = 3, end = 3 } [ { start = 1, end = 1 } ]
                        |> Expect.equal
                            { from = 0
                            , to = 3
                            , text = " "
                            , code = "  ab"
                            , primary = { start = 1, end = 1 }
                            , others = [ { start = 0, end = 0 } ]
                            }
            , test "a backspace on selections only deletes them" <|
                \_ ->
                    Cursor.edit Cursor.Backspace "ab ab" { start = 0, end = 2 } [ { start = 3, end = 5 } ]
                        |> .code
                        |> Expect.equal " "
            , test "a forward delete deletes after every caret" <|
                \_ ->
                    Cursor.edit Cursor.Delete "ab ab" { start = 0, end = 0 } [ { start = 3, end = 3 } ]
                        |> Expect.equal
                            { from = 0
                            , to = 4
                            , text = "b "
                            , code = "b b"
                            , primary = { start = 0, end = 0 }
                            , others = [ { start = 2, end = 2 } ]
                            }
            , test "a backspace at the start of the code deletes nothing there" <|
                \_ ->
                    Cursor.edit Cursor.Backspace "ab" { start = 2, end = 2 } [ { start = 0, end = 0 } ]
                        |> Expect.equal
                            { from = 0
                            , to = 2
                            , text = "a"
                            , code = "a"
                            , primary = { start = 1, end = 1 }
                            , others = [ { start = 0, end = 0 } ]
                            }
            , test "carets that end up in the same place become one" <|
                \_ ->
                    Cursor.edit Cursor.Backspace "ab" { start = 1, end = 1 } [ { start = 0, end = 0 } ]
                        |> (\{ primary, others } -> ( primary, others ))
                        |> Expect.equal ( { start = 0, end = 0 }, [] )
            , test "one cursor is edited alone" <|
                \_ ->
                    Cursor.edit (Cursor.Insert "\n") "ab" { start = 1, end = 1 } []
                        |> Expect.equal { from = 1, to = 1, text = "\n", code = "a\nb", primary = { start = 2, end = 2 }, others = [] }
            ]
        ]
