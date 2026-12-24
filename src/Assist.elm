module Assist exposing (Patch, Plan, ask, comment, plan)

{-| Asking the model behind Codex to change the shader. The prompt is a comment
in the code, and the answer is patches by line and column, which become one
edit of the editor.
-}

import Codex
import Json.Decode as Decode
import Json.Encode as Encode


{-| `text` goes in place of what is between `from` and `to`. Lines and columns
start at 1, and `to` is the first character left alone.
-}
type alias Patch =
    { from : { line : Int, column : Int }
    , to : { line : Int, column : Int }
    , text : String
    }


{-| The patches as one replacement of `from` to `to`, offsets in the code.
-}
type alias Plan =
    { from : Int
    , to : Int
    , text : String
    }


{-| The text of the comment lines around the caret, when it is on one.
-}
comment : Int -> String -> Maybe String
comment caret code =
    let
        lines =
            String.split "\n" code

        at =
            List.length (String.indexes "\n" (String.left caret code))

        said line =
            if String.startsWith "//" (String.trim line) then
                Just (String.trim (String.dropLeft 2 (String.trim line)))

            else
                Nothing
    in
    Maybe.andThen said (List.head (List.drop at lines))
        |> Maybe.map
            (\_ ->
                let
                    run =
                        List.foldr
                            (\line taken ->
                                case ( taken.open, said line ) of
                                    ( True, Just words ) ->
                                        { taken | words = words :: taken.words }

                                    ( True, Nothing ) ->
                                        { taken | open = False }

                                    ( False, _ ) ->
                                        { taken | open = False }
                            )
                            { open = True, words = [] }
                            >> .words

                    above =
                        run (List.take at lines)

                    below =
                        List.reverse (run (List.reverse (List.drop at lines)))
                in
                String.trim (String.join "\n" (above ++ below))
            )
        |> Maybe.andThen
            (\words ->
                if String.isEmpty words then
                    Nothing

                else
                    Just words
            )


{-| The request for patches to `code` that do what `prompt` says. `image` is the
canvas as the user sees it, a data URL.
-}
ask : { session : Codex.Session, model : String, effort : Maybe String, speed : Codex.Speed, prompt : String, code : String, image : Maybe String } -> Codex.Request (List Patch)
ask { session, model, effort, speed, prompt, code, image } =
    { method = "POST"
    , url = "/openai/chatgpt/codex/responses"
    , headers = [ ( "authorization", "Bearer " ++ session.access ), ( "chatgpt-account-id", session.account ) ]
    , mime = "application/json"
    , body =
        Encode.encode 0
            (Encode.object
                (List.concat
                    [ [ ( "model", Encode.string model )
                      , ( "stream", Encode.bool True )
                      , ( "store", Encode.bool False )
                      , ( "instructions", Encode.string instructions )
                      , ( "input"
                        , Encode.list identity
                            [ Encode.object
                                [ ( "type", Encode.string "message" )
                                , ( "role", Encode.string "user" )
                                , ( "content"
                                  , Encode.list Encode.object
                                        (List.filterMap identity
                                            [ Just
                                                [ ( "type", Encode.string "input_text" )
                                                , ( "text", Encode.string ("Request:\n" ++ prompt ++ "\n\nShader, each line after its number and a bar:\n" ++ numbered code) )
                                                ]
                                            , Maybe.map (\url -> [ ( "type", Encode.string "input_image" ), ( "image_url", Encode.string url ) ]) image
                                            ]
                                        )
                                  )
                                ]
                            ]
                        )
                      , ( "text"
                        , Encode.object
                            [ ( "format"
                              , Encode.object
                                    [ ( "type", Encode.string "json_schema" )
                                    , ( "name", Encode.string "patches" )
                                    , ( "strict", Encode.bool True )
                                    , ( "schema", schema )
                                    ]
                              )
                            ]
                        )
                      ]
                    , case effort of
                        Just level ->
                            [ ( "reasoning", Encode.object [ ( "effort", Encode.string level ) ] ) ]

                        Nothing ->
                            []
                    , case speed of
                        Codex.Fast ->
                            [ ( "service_tier", Encode.string "priority" ) ]

                        Codex.Standard ->
                            []
                    ]
                )
            )
    , expect = Codex.expect answer
    }


numbered : String -> String
numbered code =
    String.split "\n" code
        |> List.indexedMap (\index line -> String.fromInt (index + 1) ++ "|" ++ line)
        |> String.join "\n"


instructions : String
instructions =
    """You edit the WGSL shader of a WebGPU playground. The request is a comment the user wrote in the shader. Answer with patches to the shader that carry it out, and nothing else.

Write correct, readable WGSL that is cheap for the GPU and for memory: no needless texture samples, branches, loops or temporaries, work done once instead of per pixel where possible, and no dead code. Keep the style of the shader and change only what the request needs. Leave the request comment where it is.

When there is an image, it is the canvas as the user sees it while asking: one frame, scaled down, without the editor that covers it. Use it to understand what the request refers to. It comes from the last version the user rendered, which may be older than the shader given.

Never name a variable, parameter, function, struct or field with a WGSL keyword or reserved word, pick another name.
- keywords: alias, continuing, default, diagnostic, discard, enable, loop, override, requires.
- reserved: active, as, attribute, auto, cast, coherent, common, compile, demote, do, export, external, filter, final, from, get, highp, import, inline, layout, lowp, macro, match, mediump, meta, mod, module, move, new, of, operator, pass, patch, partition, precise, precision, ref, register, require, resource, self, set, shared, smooth, static, std, super, target, template, this, type, union, use, using, varying, where, with, yield.

How the playground runs the shader:
- One module with exactly one @vertex and one @fragment function. Three vertices are drawn, a triangle that covers the screen, to one color target.
- All bindings are in @group(0). @binding(0) is a uniform buffer of at most 256 bytes, a struct declared in the shader.
- A field of that struct is filled every frame when a line comment after it, on its line, has one of these words. Fields are f32, i32, u32 or vec2, vec3, vec4 of them, and values are written as the field's scalar type. Fields without such a comment take space and stay zero.
  - @resolution: the canvas size in pixels, two values.
  - @time: seconds since the page opened, one value.
  - @mouse: the pointer's position in pixels, two values.
  - @mic.volume: how loud the microphone is, 0 to 1, one f32.
  - @mic.bands: the microphone's low, middle and high frequencies, 0 to 1 each, a vec3f.
  - @tab.volume: how loud the browser tab the user shares is, 0 to 1, one f32.
  - @tab.bands: the shared tab's low, middle and high frequencies, 0 to 1 each, a vec3f.
  - @bpm: the tempo the user taps with Option + T or a button, in beats per minute, 128 until tapped twice, one f32.
  - @beat: where the current beat of that tempo is, from 0 at the beat up to 1 just before the next, starting again on each tap, one f32.
  - @toggle.0 to @toggle.4: five toggles the user flips with Option + 0 to Option + 4 or on their phone remote, 1 when on and 0 when off, off at first, one value each.
  - @pad.0 and @pad.1: the first and second finger on the touch pad of the user's phone remote, x from 0 at the left to 1 at the right and y from 0 at the bottom to 1 at the top, a vec2f, or a vec3f whose z is 1 while the finger is down. A lifted finger keeps its place, and it is 0.5, 0.5 before the first touch.
  - @slider.0 to @slider.4: five sliders of that remote, 0 at the bottom to 1 at the top, 0 at first, one f32 each.
- Another binding is filled when a line comment after its declaration, on its line, has one of these words. All are for the fragment stage only.
  - @cam.frame: a texture_external with the camera's picture, sampled with textureSampleBaseClampToEdge.
  - @tab.frame: a texture_external with the shared tab's picture, sampled the same way.
  - @remote.frame: a texture_external with the picture of the camera of the user's phone remote, sampled the same way.
  - @mic.spectrum: a texture_2d<f32> one pixel high with the microphone's frequencies in its red channel, 0 to 1 each, from 0 Hz at the left to half the sample rate at the right, evenly spaced in hertz, sampled with textureSample and the @sampler.
  - @tab.spectrum: a texture_2d<f32> with the shared tab's frequencies, the same way.
  - @sampler: a sampler that filters linearly.
- Nothing else is bound: no other textures, buffers or uniforms exist.

Patches:
- Each replaces the text from start_line, start_column up to, not including, end_line, end_column with text. Lines and columns start at 1 and count the shader as given, without the line numbers and bars. The column after a line's last character is its length plus 1.
- To insert, start and end are the same place. To delete, text is empty. To replace whole lines, start at column 1 of the first and end at column 1 of the line after the last, with text ending in a line break.
- Patches must not overlap, and all of them count against the shader as given, not as changed by the others."""


schema : Encode.Value
schema =
    let
        whole =
            Encode.object [ ( "type", Encode.string "integer" ) ]

        fields =
            [ "start_line", "start_column", "end_line", "end_column" ]
    in
    Encode.object
        [ ( "type", Encode.string "object" )
        , ( "additionalProperties", Encode.bool False )
        , ( "required", Encode.list Encode.string [ "patches" ] )
        , ( "properties"
          , Encode.object
                [ ( "patches"
                  , Encode.object
                        [ ( "type", Encode.string "array" )
                        , ( "items"
                          , Encode.object
                                [ ( "type", Encode.string "object" )
                                , ( "additionalProperties", Encode.bool False )
                                , ( "required", Encode.list Encode.string (fields ++ [ "text" ]) )
                                , ( "properties", Encode.object (List.map (\field -> ( field, whole )) fields ++ [ ( "text", Encode.object [ ( "type", Encode.string "string" ) ] ) ]) )
                                ]
                          )
                        ]
                  )
                ]
          )
        ]


{-| The patches in a stream of server-sent events: the answer's text comes in
pieces, and is JSON once whole.
-}
answer : String -> Result String (List Patch)
answer stream =
    String.split "\n\n" stream
        |> List.foldl
            (\block written ->
                case String.lines block |> List.filter (String.startsWith "data:") |> List.map (String.dropLeft 5 >> String.trim) |> String.concat of
                    "" ->
                        written

                    data ->
                        Result.map2 (++) written (Decode.decodeString piece data |> Result.mapError Decode.errorToString |> Result.andThen identity)
            )
            (Ok "")
        |> Result.andThen
            (Decode.decodeString (Decode.field "patches" (Decode.list patch))
                >> Result.mapError (\error -> "unexpected answer: " ++ Decode.errorToString error)
            )


piece : Decode.Decoder (Result String String)
piece =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "response.output_text.delta" ->
                        Decode.map Ok (Decode.field "delta" Decode.string)

                    "response.failed" ->
                        Decode.map Err (Decode.oneOf [ Decode.at [ "response", "error", "message" ] Decode.string, Decode.succeed "the model failed" ])

                    "response.incomplete" ->
                        Decode.succeed (Err "the answer was cut short")

                    "error" ->
                        Decode.map Err (Decode.oneOf [ Decode.field "message" Decode.string, Decode.at [ "error", "message" ] Decode.string, Decode.succeed "the model failed" ])

                    _ ->
                        Decode.succeed (Ok "")
            )


patch : Decode.Decoder Patch
patch =
    Decode.map5 (\fromLine fromColumn toLine toColumn text -> { from = { line = fromLine, column = fromColumn }, to = { line = toLine, column = toColumn }, text = text })
        (Decode.field "start_line" Decode.int)
        (Decode.field "start_column" Decode.int)
        (Decode.field "end_line" Decode.int)
        (Decode.field "end_column" Decode.int)
        (Decode.field "text" Decode.string)


{-| What the patches do to `code`, or why they can't be applied.
-}
plan : List Patch -> String -> Result String Plan
plan patches code =
    let
        lines =
            String.split "\n" code

        offset { line, column } =
            if line < 1 || line > List.length lines + 1 || column < 1 then
                Nothing

            else
                Just
                    (min (String.length code)
                        (List.sum (List.map (String.length >> (+) 1) (List.take (line - 1) lines))
                            + min (column - 1) (Maybe.withDefault 0 (Maybe.map String.length (List.head (List.drop (line - 1) lines))))
                        )
                    )

        placed =
            List.map
                (\{ from, to, text } ->
                    Maybe.map2 (\start end -> { start = start, end = end, text = text })
                        (offset from)
                        (offset to)
                )
                patches
                |> List.foldr (Maybe.map2 (::)) (Just [])
                |> Maybe.map (List.sortBy .start)

        apart spans =
            List.all identity (List.map2 (\before after -> before.end <= after.start) spans (List.drop 1 spans))
    in
    case placed of
        Nothing ->
            Err "A patch is outside the code."

        Just [] ->
            Err "No changes proposed."

        Just ((first :: _) as spans) ->
            if List.any (\{ start, end } -> start > end) spans then
                Err "A patch ends before it starts."

            else if not (apart spans) then
                Err "Patches overlap."

            else
                let
                    to =
                        Maybe.withDefault first.end (List.maximum (List.map .end spans))
                in
                Ok
                    { from = first.start
                    , to = to
                    , text =
                        List.foldr (\{ start, end, text } rest -> String.left start rest ++ text ++ String.dropLeft end rest) code spans
                            |> String.dropLeft first.start
                            |> String.dropRight (String.length code - to)
                    }
