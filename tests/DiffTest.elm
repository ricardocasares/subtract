module DiffTest exposing (suite)

import Diff
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Diff"
        [ test "the same code has no changes" <|
            \_ ->
                Diff.lines "a\nb" "a\nb"
                    |> Expect.equal { added = [], deleted = [] }
        , test "added lines are numbered in the new code" <|
            \_ ->
                Diff.lines "a\nb" "a\nx\ny\nb"
                    |> Expect.equal { added = [ 2, 3 ], deleted = [] }
        , test "deleted lines are at the line that took their place" <|
            \_ ->
                Diff.lines "a\nb\nc\nd" "a\nd"
                    |> Expect.equal { added = [], deleted = [ 2 ] }
        , test "lines deleted from the end are after the last line" <|
            \_ ->
                Diff.lines "a\nb" "a"
                    |> Expect.equal { added = [], deleted = [ 2 ] }
        , test "a changed line is deleted and added" <|
            \_ ->
                Diff.lines "a\nb\nc" "a\nx\nc"
                    |> Expect.equal { added = [ 2 ], deleted = [ 2 ] }
        , test "lines kept between two changes are not changes" <|
            \_ ->
                Diff.lines "a\nb\nc\nd\ne" "x\nb\nc\ne\nf"
                    |> Expect.equal { added = [ 1, 5 ], deleted = [ 1, 4 ] }
        ]
