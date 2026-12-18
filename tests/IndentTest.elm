module IndentTest exposing (suite)

import Expect
import Indent
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Indent.tab"
        [ test "tab at the caret inserts four spaces" <|
            \_ ->
                Indent.tab False { value = "ab", start = 1, end = 1 }
                    |> Expect.equal { from = 1, to = 1, text = "    ", start = 5, end = 5 }
        , test "tab on a selection indents every line it touches" <|
            \_ ->
                Indent.tab False { value = "a\nbc\nd\ne", start = 3, end = 6 }
                    |> Expect.equal { from = 2, to = 6, text = "    bc\n    d", start = 7, end = 14 }
        , test "a selection that ends at a line start leaves that line alone" <|
            \_ ->
                Indent.tab False { value = "a\nb\nc", start = 0, end = 2 }
                    |> Expect.equal { from = 0, to = 1, text = "    a", start = 4, end = 6 }
        , test "shift tab at the caret outdents its line and keeps the caret on its text" <|
            \_ ->
                Indent.tab True { value = "x\n      let a", start = 9, end = 9 }
                    |> Expect.equal { from = 2, to = 13, text = "  let a", start = 5, end = 5 }
        , test "shift tab removes what indentation there is, up to four spaces or a tab" <|
            \_ ->
                Indent.tab True { value = "  a\n\tb\nc", start = 0, end = 8 }
                    |> Expect.equal { from = 0, to = 8, text = "a\nb\nc", start = 0, end = 5 }
        , test "shift tab with the caret in the indentation stays on the line" <|
            \_ ->
                Indent.tab True { value = "a\n    b", start = 3, end = 3 }
                    |> Expect.equal { from = 2, to = 7, text = "b", start = 2, end = 2 }
        ]
