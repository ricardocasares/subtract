module AssistTest exposing (suite)

import Assist
import Codex
import Dict
import Expect
import Http
import Json.Decode as Decode
import Test exposing (Test, describe, test)
import Time


suite : Test
suite =
    describe "Assist"
        [ describe "comment"
            [ test "the caret on a comment line gives the whole run of comment lines" <|
                \_ ->
                    Assist.comment 22 "let a = 1;\n// make it\n  // spin faster\nlet b = 2;\n// other"
                        |> Expect.equal (Just "make it\nspin faster")
            , test "the caret on the last line of the run gives the same" <|
                \_ ->
                    Assist.comment 30 "let a = 1;\n// make it\n  // spin faster\nlet b = 2;"
                        |> Expect.equal (Just "make it\nspin faster")
            , test "the caret on code gives nothing, even with a comment after the code" <|
                \_ ->
                    Assist.comment 3 "time: f32, // @time\n// hello"
                        |> Expect.equal Nothing
            , test "an empty comment gives nothing" <|
                \_ ->
                    Assist.comment 1 "//\nlet a = 1;"
                        |> Expect.equal Nothing
            ]
        , describe "ask"
            [ test "the request has the model, the effort, the tier, the prompt and the numbered code" <|
                \_ ->
                    (Assist.ask { session = session, model = "m", effort = Just "high", speed = Codex.Fast, prompt = "spin", code = "a\nb", image = Nothing }).body
                        |> Decode.decodeString
                            (Decode.map5 (\model effort tier stream said -> ( ( model, effort, tier ), stream, said ))
                                (Decode.field "model" Decode.string)
                                (Decode.at [ "reasoning", "effort" ] Decode.string)
                                (Decode.field "service_tier" Decode.string)
                                (Decode.field "stream" Decode.bool)
                                (Decode.at [ "input" ] (Decode.index 0 (Decode.at [ "content" ] (Decode.index 0 (Decode.field "text" Decode.string)))))
                            )
                        |> Expect.equal (Ok ( ( "m", "high", "priority" ), True, "Request:\nspin\n\nShader, each line after its number and a bar:\n1|a\n2|b" ))
            , test "without effort or fast mode neither is sent" <|
                \_ ->
                    (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "spin", code = "a", image = Nothing }).body
                        |> Decode.decodeString (Decode.keyValuePairs Decode.value)
                        |> Result.map (List.map Tuple.first >> List.filter (\key -> key == "reasoning" || key == "service_tier"))
                        |> Expect.equal (Ok [])
            , test "an image goes after the text" <|
                \_ ->
                    (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "spin", code = "a", image = Just "data:image/jpeg;base64,eA==" }).body
                        |> Decode.decodeString
                            (Decode.at [ "input" ]
                                (Decode.index 0
                                    (Decode.field "content"
                                        (Decode.map2 Tuple.pair
                                            (Decode.list (Decode.field "type" Decode.string))
                                            (Decode.index 1 (Decode.field "image_url" Decode.string))
                                        )
                                    )
                                )
                            )
                        |> Expect.equal (Ok ( [ "input_text", "input_image" ], "data:image/jpeg;base64,eA==" ))
            , test "without an image only the text goes" <|
                \_ ->
                    (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "spin", code = "a", image = Nothing }).body
                        |> Decode.decodeString (Decode.at [ "input" ] (Decode.index 0 (Decode.field "content" (Decode.list (Decode.field "type" Decode.string)))))
                        |> Expect.equal (Ok [ "input_text" ])
            , test "the patches come out of the stream's pieces of text" <|
                \_ ->
                    ok (String.join "\n\n" [ "event: response.created\ndata: {\"type\":\"response.created\"}", "data: {\"type\":\"response.output_text.delta\",\"delta\":\"{\\\"patches\\\":[{\\\"start_line\\\":1,\\\"start_column\\\":2,\"}", "data: {\"type\":\"response.output_text.delta\",\"delta\":\"\\\"end_line\\\":3,\\\"end_column\\\":4,\\\"text\\\":\\\"x\\\"}]}\"}", "data: {\"type\":\"response.completed\"}", "" ])
                        |> (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "", code = "", image = Nothing }).expect
                        |> Expect.equal (Ok [ { from = { line = 1, column = 2 }, to = { line = 3, column = 4 }, text = "x" } ])
            , test "a failed stream is an error with what the model said" <|
                \_ ->
                    ok "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"message\":\"No quota.\"}}}\n\n"
                        |> (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "", code = "", image = Nothing }).expect
                        |> Expect.equal (Err "No quota.")
            , test "a refused request is an error with its status" <|
                \_ ->
                    Http.BadStatus_ (metadata 401) "{\"detail\":\"Expired.\"}"
                        |> (Assist.ask { session = session, model = "m", effort = Nothing, speed = Codex.Standard, prompt = "", code = "", image = Nothing }).expect
                        |> Expect.equal (Err "HTTP 401: Expired.")
            ]
        , describe "plan"
            [ test "patches become one replacement, counted against the code as it was" <|
                \_ ->
                    Assist.plan
                        [ { from = { line = 3, column = 1 }, to = { line = 3, column = 2 }, text = "C" }
                        , { from = { line = 1, column = 2 }, to = { line = 1, column = 3 }, text = "XY" }
                        ]
                        "abc\ndef\nghi"
                        |> Expect.equal
                            (Ok
                                { from = 1
                                , to = 9
                                , text = "XYc\ndef\nC"
                                }
                            )
            , test "whole lines are replaced from column 1 to column 1 of the next line" <|
                \_ ->
                    Assist.plan [ { from = { line = 2, column = 1 }, to = { line = 3, column = 1 }, text = "x\ny\n" } ] "a\nb\nc"
                        |> Result.map (\{ from, to, text } -> ( from, to, text ))
                        |> Expect.equal (Ok ( 2, 4, "x\ny\n" ))
            , test "an insertion has the same start and end, and may be after the last line" <|
                \_ ->
                    Assist.plan [ { from = { line = 2, column = 1 }, to = { line = 2, column = 1 }, text = "\nb" } ] "a"
                        |> Result.map (\{ from, to, text } -> ( from, to, text ))
                        |> Expect.equal (Ok ( 1, 1, "\nb" ))
            , test "a column past the end of its line means the end of the line" <|
                \_ ->
                    Assist.plan [ { from = { line = 1, column = 9 }, to = { line = 1, column = 9 }, text = "!" } ] "ab\ncd"
                        |> Result.map (\{ from, to } -> ( from, to ))
                        |> Expect.equal (Ok ( 2, 2 ))
            , test "overlapping patches are refused" <|
                \_ ->
                    Assist.plan
                        [ { from = { line = 1, column = 1 }, to = { line = 1, column = 3 }, text = "" }
                        , { from = { line = 1, column = 2 }, to = { line = 1, column = 4 }, text = "" }
                        ]
                        "abcd"
                        |> Expect.equal (Err "Patches overlap.")
            , test "a patch outside the code is refused" <|
                \_ ->
                    Assist.plan [ { from = { line = 9, column = 1 }, to = { line = 9, column = 1 }, text = "x" } ] "a"
                        |> Expect.equal (Err "A patch is outside the code.")
            , test "no patches is an error" <|
                \_ ->
                    Assist.plan [] "a"
                        |> Expect.equal (Err "No changes proposed.")
            ]
        ]


session : { access : String, refresh : String, account : String, expires : Time.Posix }
session =
    { access = "access-token", refresh = "refresh-token", account = "account", expires = Time.millisToPosix 0 }


ok : String -> Http.Response String
ok =
    Http.GoodStatus_ (metadata 200)


metadata : Int -> Http.Metadata
metadata statusCode =
    { url = "", statusCode = statusCode, statusText = "", headers = Dict.empty }
