module MainTest exposing (suite)

import Codex
import Expect
import Html.Attributes
import InteropDefinitions as Interop
import Json.Decode as Decode
import Json.Encode as Encode
import Main
import ProgramTest exposing (ProgramTest)
import Set
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import TsJson.Decode as TsDecode


start : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
start =
    ProgramTest.createElement
        { init = Main.init
        , update = Main.update
        , view = Main.view
        }
        |> ProgramTest.start (flags "Mac")


stored : String -> String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
stored key value =
    interop [ ( "tag", Encode.string "ReadLocalStorageOk" ), ( "key", Encode.string key ), ( "value", Encode.string value ) ]


suite : Test
suite =
    describe "Main"
        [ test "starts signed out of Open AI" <|
            \_ ->
                start
                    |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.containing [ Selector.text "Open AI" ] ]
        , test "taps set the tempo, and a pause starts a new count" <|
            \_ ->
                let
                    tapped times =
                        List.foldl (\at -> ProgramTest.update (Main.Tapped at)) start times
                            |> ProgramTest.expectModel (\model -> Expect.within (Expect.Absolute 0.01) 120 model.tap.bpm)
                in
                Expect.all
                    [ \_ -> tapped [ 0, 500, 1000, 1500 ]
                    , \_ -> tapped [ 0, 900, 5000, 5500 ]
                    , \_ -> tapped [ 0, 500, 9000 ]
                    ]
                    ()
        , test "clicking the tempo button taps the beat" <|
            \_ ->
                let
                    pressed label at =
                        ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" label) ])
                            (Event.custom "mousedown" (Encode.object [ ( "timeStamp", Encode.float at ) ]))
                in
                start
                    |> pressed "Tap tempo: 128 BPM" 0
                    |> pressed "Tap tempo: 128 BPM" 500
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Tap tempo: 120 BPM") ]
        , test "the counter starts at 128, then shows the tapped tempo padded to three digits" <|
            \_ ->
                let
                    showing digits =
                        ProgramTest.ensureViewHas [ Selector.tag "button", Selector.containing [ Selector.text digits ] ]
                in
                start
                    |> showing "128"
                    |> ProgramTest.update (Main.Tapped 0)
                    |> ProgramTest.update (Main.Tapped 1000)
                    |> showing "060"
                    |> ProgramTest.done
        , test "option + T taps on the way down, and option + minus or equal step the tempo" <|
            \_ ->
                let
                    shows bpm =
                        ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" ("Tap tempo: " ++ bpm ++ " BPM")) ]
                in
                start
                    |> press (option "KeyT" ++ [ ( "timeStamp", Encode.float 0 ) ])
                    |> press (option "KeyT" ++ [ ( "timeStamp", Encode.float 500 ) ])
                    |> shows "120"
                    |> press (option "KeyT" ++ [ ( "timeStamp", Encode.float 600 ), ( "repeat", Encode.bool True ) ])
                    |> shows "120"
                    |> press (option "Equal")
                    |> press (option "Equal" ++ [ ( "repeat", Encode.bool True ) ])
                    |> shows "122"
                    |> press (option "Minus")
                    |> shows "121"
                    |> ProgramTest.done
        , test "option + brackets step the editor backdrop between clear and solid, starting from the stored one" <|
            \_ ->
                let
                    shows percent =
                        ProgramTest.ensureView (Query.find [ Selector.id "scroller" ] >> Query.has [ Selector.style "background-color" ("rgb(0 0 0 / " ++ percent ++ "%)") ])
                in
                start
                    |> shows "90"
                    |> press (option "BracketLeft")
                    |> shows "80"
                    |> press (option "BracketRight")
                    |> press (option "BracketRight")
                    |> press (option "BracketRight")
                    |> shows "100"
                    |> stored "editor.hud" "10"
                    |> shows "10"
                    |> press (option "BracketLeft")
                    |> press (option "BracketLeft")
                    |> shows "0"
                    |> ProgramTest.done
        , test "the beat restarts on a tap and advances at the tempo, without jumping when it is stepped" <|
            \_ ->
                let
                    beats expected msgs =
                        List.foldl ProgramTest.update start msgs
                            |> ProgramTest.expectModel (\model -> Expect.within (Expect.Absolute 0.0001) expected model.tap.beat)
                in
                Expect.all
                    [ \_ -> beats 0.5333 [ Main.Ticked 250 ]
                    , \_ -> beats 0.5 [ Main.Tapped 0, Main.Tapped 500, Main.Ticked 250 ]
                    , \_ -> beats 0.25 [ Main.Tapped 0, Main.Tapped 500, Main.Ticked 625 ]
                    , \_ -> beats 0.5 [ Main.Tapped 0, Main.Tapped 500, Main.Ticked 250, Main.Nudged 1 ]
                    , \_ -> beats 0 [ Main.Tapped 0, Main.Tapped 500, Main.Ticked 250, Main.Tapped 750 ]
                    ]
                    ()
        , test "option with a digit flips its switch and option with 0 inverts them all" <|
            \_ ->
                start
                    |> press (option "Digit1")
                    |> press (option "Digit3")
                    |> press (option "Digit3")
                    |> press (option "Digit0")
                    |> ProgramTest.expectModel (\model -> Expect.equal [ 2, 3, 4, 5, 6, 7, 8, 9 ] (Set.toList model.switches))
        , test "escape does not tap" <|
            \_ ->
                start
                    |> press (plain "Escape" ++ [ ( "timeStamp", Encode.float 0 ), editing "" 0 0 ])
                    |> press (plain "Escape" ++ [ ( "timeStamp", Encode.float 500 ), editing "" 0 0 ])
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Tap tempo: 128 BPM") ]
        , test "command is the modifier on a Mac, control anywhere else" <|
            \_ ->
                [ ( "Mac", "metaKey" ), ( "Mac", "ctrlKey" ), ( "Other", "ctrlKey" ), ( "Other", "metaKey" ) ]
                    |> List.map (\( platform, modifier ) -> decoded platform [ ( modifier, Encode.bool True ), ( "key", Encode.string "Enter" ) ])
                    |> Expect.equal [ Ok Main.RenderPressed, Err (), Ok Main.RenderPressed, Err () ]
        , test "a held shortcut acts once" <|
            \_ ->
                decoded "Mac" (command "Enter" ++ [ ( "repeat", Encode.bool True ) ])
                    |> Expect.equal (Ok Main.KeyRepeated)
        , test "command D works with caps lock on" <|
            \_ ->
                decoded "Mac" (command "D" ++ [ editing "a b a" 0 1 ])
                    |> Expect.equal (Ok (Main.OccurrencePressed { value = "a b a", start = 0, end = 1 }))
        , test "option C and M switch to the next device, with shift to the previous" <|
            \_ ->
                [ option "KeyC", option "KeyC" ++ [ ( "shiftKey", Encode.bool True ) ], option "KeyM", option "KeyM" ++ [ ( "shiftKey", Encode.bool True ) ] ]
                    |> List.map (decoded "Mac")
                    |> Expect.equal [ Ok (Main.CamPressed Interop.Next), Ok (Main.CamPressed Interop.Previous), Ok (Main.MicPressed Interop.Next), Ok (Main.MicPressed Interop.Previous) ]
        , test "option with command or control is left to the browser" <|
            \_ ->
                [ option "KeyC" ++ [ ( "metaKey", Encode.bool True ) ], option "KeyC" ++ [ ( "ctrlKey", Encode.bool True ) ], option "KeyR" ++ [ ( "metaKey", Encode.bool True ) ] ]
                    |> List.map (decoded "Mac")
                    |> Expect.equal [ Err (), Err (), Err () ]
        , test "the previous device from none is the last one" <|
            \_ ->
                start
                    |> interop [ ( "tag", Encode.string "ListDevicesOk" ), ( "kind", Encode.string "Cam" ), ( "order", Encode.string "Previous" ), ( "devices", Encode.list Encode.object [ [ ( "id", Encode.string "a" ), ( "label", Encode.string "A" ) ], [ ( "id", Encode.string "b" ), ( "label", Encode.string "B" ) ] ] ) ]
                    |> ProgramTest.ensureView (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "B") ] >> Query.has [ Selector.text "2" ])
                    |> interop [ ( "tag", Encode.string "ListDevicesOk" ), ( "kind", Encode.string "Cam" ), ( "order", Encode.string "Previous" ), ( "devices", Encode.list Encode.object [ [ ( "id", Encode.string "a" ), ( "label", Encode.string "A" ) ], [ ( "id", Encode.string "b" ), ( "label", Encode.string "B" ) ] ] ) ]
                    |> ProgramTest.expectView (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "A") ] >> Query.has [ Selector.text "1" ])
        , test "escape leaves the cursors, then lets tab leave the editor until something is typed" <|
            \_ ->
                let
                    tab =
                        plain "Tab" ++ [ editing "a b a" 0 1 ]

                    tabs expected test_ =
                        test_
                            |> ProgramTest.ensureView
                                (Event.simulate (keydown tab)
                                    >> Event.toResult
                                    >> Result.map (\_ -> ())
                                    >> Result.mapError (\_ -> ())
                                    >> Expect.equal expected
                                )
                in
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a b a")
                    |> press (command "d" ++ [ editing "a b a" 0 1 ])
                    |> ProgramTest.ensureViewHas [ Selector.id "cursor" ]
                    |> press (plain "Escape" ++ [ editing "a b a" 0 1 ])
                    |> ProgramTest.ensureViewHasNot [ Selector.id "cursor" ]
                    |> tabs (Ok ())
                    |> press (plain "Escape" ++ [ editing "a b a" 0 1 ])
                    |> tabs (Err ())
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a b a c")
                    |> tabs (Ok ())
                    |> ProgramTest.done
        , test "command shift enter asks Open AI, and escape cancels" <|
            \_ ->
                start
                    |> signIn
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "// x")
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "// x" ), ( "pipeline", Encode.null ) ]
                    |> press (command "Enter" ++ [ ( "shiftKey", Encode.bool True ), editing "// x" 4 4 ])
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Asking Open AI…") ]
                    |> press (plain "Escape")
                    |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "aria-label" "Asking Open AI…") ]
        , test "command K opens and closes the shortcuts, which keep the other keys out" <|
            \_ ->
                start
                    |> press (command "k")
                    |> ProgramTest.ensureViewHas [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" "") ]
                    |> ProgramTest.ensureView
                        (\view ->
                            [ option "KeyR", option "KeyC", command "e" ]
                                |> List.map (\fields -> Event.simulate (keydown fields) view |> Event.toResult |> Result.mapError (\_ -> ()))
                                |> Expect.equal [ Err (), Err (), Err () ]
                        )
                    |> press (command "k")
                    |> ProgramTest.expectViewHasNot [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" "") ]
        , test "the shortcuts have a button to reset the editor to the demo" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "mine")
                    |> press (command "k")
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.tag "button", Selector.containing [ Selector.text "Reset to the demo code" ] ]) Event.click
                    |> ProgramTest.expectViewHasNot [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" "") ]
        , test "a dot blinks once a beat" <|
            \_ ->
                start
                    |> ProgramTest.ensureViewHas [ Selector.class "animate-beat", Selector.style "animation-duration" "0.46875s" ]
                    |> ProgramTest.update (Main.Tapped 0)
                    |> ProgramTest.update (Main.Tapped 500)
                    |> ProgramTest.expectViewHas [ Selector.class "animate-beat", Selector.style "animation-duration" "0.5s" ]
        , test "typing in the editor changes the code" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "fn main() {}")
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "fn main() {}") ]
        , test "a picked model is kept after signing out and in again" <|
            \_ ->
                start
                    |> signIn
                    |> ProgramTest.update (Main.ModelPicked second)
                    |> ProgramTest.update Main.LogoutPressed
                    |> signIn
                    |> ProgramTest.expectView (Query.find [ Selector.id "openai" ] >> Query.has [ Selector.text "Second" ])
        , test "code fixed after a lost GPU came back is rendered" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "broken")
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "broken" ), ( "error", Encode.string "no" ), ( "faults", Encode.list identity [ fault 1 0 6 ] ) ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "fixed")
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "fixed" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Shader running") ]
        , test "a session nobody is waiting for does not sign in" <|
            \_ ->
                start
                    |> ProgramTest.update (Main.GotSession (Ok { access = "access", refresh = "refresh", account = "account", expires = Time.millisToPosix 0 }))
                    |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.containing [ Selector.text "Open AI" ] ]
        , test "a camera that was disconnected is reported" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "@group(0) @binding(1) var cam: texture_external; // @cam.frame")
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "@group(0) @binding(1) var cam: texture_external; // @cam.frame" ), ( "pipeline", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "ListDevicesOk" ), ( "kind", Encode.string "Cam" ), ( "order", Encode.string "Next" ), ( "devices", Encode.list Encode.object [ [ ( "id", Encode.string "a" ), ( "label", Encode.string "A" ) ] ] ) ]
                    |> interop [ ( "tag", Encode.string "AcquireCamOk" ), ( "device", Encode.string "a" ), ( "cam", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Shader running") ]
                    |> interop [ ( "tag", Encode.string "CamLost" ), ( "device", Encode.string "a" ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Camera: The device was disconnected.") ]
        , test "command D on a selection marks its next occurrence" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a b a")
                    |> ProgramTest.ensureViewHasNot [ Selector.id "cursor" ]
                    |> press (command "d" ++ [ editing "a b a" 0 1 ])
                    |> ProgramTest.ensureViewHas [ Selector.id "cursor", Selector.containing [ Selector.text "a" ] ]
                    |> ProgramTest.ensureViewHas [ Selector.id "cursor", Selector.class "bg-white", Selector.class "text-black" ]
                    |> ProgramTest.ensureView (Query.findAll [ Selector.class "bg-[#ff9e64]", Selector.class "text-black", Selector.exactText "a" ] >> Query.count (Expect.equal 1))
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.class "selection:bg-transparent" ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) Event.mouseDown
                    |> ProgramTest.expectViewHasNot [ Selector.id "cursor" ]
        , test "command F searches the word under the caret" <|
            \_ ->
                decoded "Mac" (command "f" ++ [ editing "a b a" 4 4 ])
                    |> Expect.equal (Ok (Main.SearchPressed { value = "a b a", start = 4, end = 4 }))
        , test "J and K step through the matches of a search until escape leaves it" <|
            \_ ->
                let
                    keys key expected test_ =
                        test_
                            |> ProgramTest.ensureView
                                (Event.simulate (keydown (plain key))
                                    >> Event.toResult
                                    >> Result.map (\_ -> ())
                                    >> Result.mapError (\_ -> ())
                                    >> Expect.equal expected
                                )

                    counts count =
                        ProgramTest.ensureViewHas [ Selector.tag "footer", Selector.containing [ Selector.text count ] ]
                in
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a b a b a")
                    |> keys "j" (Err ())
                    |> ProgramTest.ensureViewHasNot [ Selector.class "bg-[#ff9e64]" ]
                    |> press (command "f" ++ [ editing "a b a b a" 4 4 ])
                    |> counts "2/3"
                    |> ProgramTest.ensureView (Query.findAll [ Selector.class "bg-[#ff9e64]", Selector.exactText "a" ] >> Query.count (Expect.equal 2))
                    |> ProgramTest.ensureView (Query.findAll [ Selector.class "bg-white", Selector.exactText "a" ] >> Query.count (Expect.equal 1))
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.class "selection:bg-transparent" ]
                    |> press (plain "k")
                    |> counts "3/3"
                    |> press (plain "k")
                    |> counts "1/3"
                    |> press (plain "j")
                    |> counts "3/3"
                    |> keys "x" (Ok ())
                    |> press (plain "x")
                    |> counts "3/3"
                    |> press (plain "Escape")
                    |> ProgramTest.ensureViewHasNot [ Selector.tag "footer", Selector.containing [ Selector.text "3/3" ] ]
                    |> ProgramTest.ensureViewHasNot [ Selector.class "bg-[#ff9e64]" ]
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.class "selection:bg-[#515c7e]/50" ]
                    |> keys "j" (Err ())
                    |> ProgramTest.done
        , test "a search needs a word under the caret" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a + a")
                    |> press (command "f" ++ [ editing "a + a" 2 2 ])
                    |> ProgramTest.expectViewHasNot [ Selector.tag "footer", Selector.containing [ Selector.text "/2" ] ]
        , test "the status bar shows the line and column of the moving end of the selection" <|
            \_ ->
                let
                    selected direction =
                        ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ])
                            (Event.custom "selectionchange"
                                (Encode.object [ ( "target", Encode.object [ ( "selectionStart", Encode.int 1 ), ( "selectionEnd", Encode.int 5 ), ( "selectionDirection", Encode.string direction ) ] ) ])
                            )
                in
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "ab\ncd")
                    |> selected "forward"
                    |> ProgramTest.ensureViewHas [ Selector.tag "footer", Selector.containing [ Selector.text "L2:C3" ] ]
                    |> selected "backward"
                    |> ProgramTest.expectViewHas [ Selector.tag "footer", Selector.containing [ Selector.text "L1:C2" ] ]
        , test "the gutter numbers the lines and marks the ones with an error" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\n\nb")
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "a\n\nb" ), ( "error", Encode.string "no" ), ( "faults", Encode.list identity [ fault 3 3 4 ] ) ]
                    |> ProgramTest.expectView
                        (Query.find [ Selector.id "gutter" ]
                            >> Query.children []
                            >> Expect.all
                                [ Query.count (Expect.equal 3)
                                , Query.index 1 >> Query.has [ Selector.text "2" ]
                                , Query.index 1 >> Query.hasNot [ Selector.class "bg-red-400" ]
                                , Query.index 2 >> Query.has [ Selector.text "3" ]
                                , Query.index 2 >> Query.has [ Selector.class "bg-red-400" ]
                                ]
                        )
        , test "every error is underlined where it is, even one without a length" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "one two\n{")
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> ProgramTest.ensureViewHasNot [ Selector.class "decoration-wavy" ]
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "one two\n{" ), ( "error", Encode.string "no" ), ( "faults", Encode.list identity [ fault 2 9 9, fault 1 4 7 ] ) ]
                    |> ProgramTest.expectView
                        (Query.findAll [ Selector.class "decoration-wavy" ]
                            >> Expect.all
                                [ Query.count (Expect.equal 2)
                                , Query.index 0 >> Query.has [ Selector.exactText "two" ]
                                , Query.index 1 >> Query.has [ Selector.exactText "\u{00A0}" ]
                                ]
                        )
        , test "patches go in the editor and are marked in the gutter until they are rendered" <|
            \_ ->
                patched
                    |> ProgramTest.ensureView (Query.find [ Selector.id "gutter" ] >> Query.hasNot [ Selector.class "bg-green-400" ])
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nx\nc")
                    |> ProgramTest.ensureView
                        (Query.find [ Selector.id "gutter" ]
                            >> Query.children []
                            >> Expect.all
                                [ Query.index 0 >> Query.hasNot [ Selector.class "bg-green-400" ]
                                , Query.index 1 >> Query.has [ Selector.class "bg-green-400" ]
                                , Query.index 1 >> Query.has [ Selector.class "border-l-red-400" ]
                                , Query.index 2 >> Query.hasNot [ Selector.class "border-l-red-400" ]
                                ]
                        )
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "a\nx\nc" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.class "border-l-red-400" ]
                    |> ProgramTest.update Main.RenderPressed
                    |> ProgramTest.expectView (Query.find [ Selector.id "gutter" ] >> Query.hasNot [ Selector.class "border-l-red-400" ])
        , test "patches that do not compile stay marked, with their errors" <|
            \_ ->
                patched
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nx\nc")
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "a\nx\nc" ), ( "error", Encode.string "no" ), ( "faults", Encode.list identity [ fault 2 2 3 ] ) ]
                    |> ProgramTest.update Main.RenderPressed
                    |> ProgramTest.expectView (Query.find [ Selector.id "gutter" ] >> Query.children [] >> Query.index 1 >> Query.has [ Selector.class "bg-green-400", Selector.class "bg-red-400" ])
        , test "edits are marked against the last rendered code, until they are undone or rendered" <|
            \_ ->
                asked
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nmine")
                    |> ProgramTest.ensureView (Query.find [ Selector.id "gutter" ] >> Query.children [] >> Query.index 2 >> Query.has [ Selector.class "bg-green-400" ])
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nc")
                    |> ProgramTest.ensureView (Query.find [ Selector.id "gutter" ] >> Query.hasNot [ Selector.class "bg-green-400" ])
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nmine")
                    |> ProgramTest.update Main.RenderPressed
                    |> ProgramTest.ensureView (Query.find [ Selector.id "gutter" ] >> Query.has [ Selector.class "bg-green-400" ])
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "a\nb\nmine" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectView (Query.find [ Selector.id "gutter" ] >> Query.hasNot [ Selector.class "bg-green-400" ])
        , test "patches the editor refuses are put in the code" <|
            \_ ->
                patched
                    |> interop [ ( "tag", Encode.string "ReplaceTextErr" ), ( "error", Encode.string "Edit refused." ) ]
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "a\nx\nc") ]
        , test "patches for code that changed meanwhile are refused" <|
            \_ ->
                asked
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nmine")
                    |> answered
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: The code changed since asking.") ]
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "a\nb\nmine") ]
        , test "patches show the hidden editor" <|
            \_ ->
                asked
                    |> ProgramTest.update Main.HidePressed
                    |> ProgramTest.ensureViewHas [ Selector.id "scroller", Selector.class "invisible" ]
                    |> answered
                    |> ProgramTest.expectView (Query.find [ Selector.id "scroller" ] >> Query.hasNot [ Selector.class "invisible" ])
        , test "a saved draft is restored" <|
            \_ ->
                start
                    |> stored "editor.draft" "draft"
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "draft") ]
        , test "a restored draft that does not compile shows its error while the last good code runs" <|
            \_ ->
                restored
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "draft") ]
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "draft" ), ( "error", Encode.string "no" ), ( "faults", Encode.list identity [ fault 1 0 5 ] ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "no") ]
                    |> ProgramTest.expectView camera
        , test "a restored draft that compiles waits to be rendered" <|
            \_ ->
                restored
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "draft" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.ensureView camera
                    |> ProgramTest.expectView (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Render") ] >> Query.has [ Selector.disabled False ])
        , test "the last good code runs again after a lost GPU, even with a broken draft" <|
            \_ ->
                restored
                    |> interop [ ( "tag", Encode.string "GpuLost" ), ( "error", Encode.string "lost" ) ]
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string good ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectView camera
        , test "option + R goes back to the last rendered code, and shift no longer resets" <|
            \_ ->
                [ option "KeyR", option "KeyR" ++ [ ( "shiftKey", Encode.bool True ) ] ]
                    |> List.map (decoded "Mac")
                    |> Expect.equal [ Ok Main.RevertPressed, Err () ]
        , test "going back shows the hidden editor, unless there is nothing to go back from" <|
            \_ ->
                start
                    |> ProgramTest.update Main.HidePressed
                    |> ProgramTest.update Main.RevertPressed
                    |> ProgramTest.ensureViewHas [ Selector.id "scroller", Selector.class "invisible" ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "mine")
                    |> ProgramTest.update Main.RevertPressed
                    |> ProgramTest.expectView (Query.find [ Selector.id "scroller" ] >> Query.hasNot [ Selector.class "invisible" ])
        , test "the status says everything the shader still needs" <|
            \_ ->
                let
                    code =
                        "struct U {\n    volume: f32, // @mic.volume\n}\n@group(0) @binding(0) var<uniform> u: U;\n" ++ good
                in
                start
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Starting the GPU…") ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input code)
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Compiling the shader…") ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string code ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Pick a camera · Pick a microphone") ]
        , test "the status bar items have a tooltip with their label and shortcut" <|
            \_ ->
                let
                    tips platform =
                        List.map
                            (\( label, keys ) ->
                                ProgramTest.expectView
                                    (Query.findAll [ Selector.attribute (Html.Attributes.attribute "role" "tooltip"), Selector.containing [ Selector.text label ] ]
                                        >> Query.first
                                        >> Query.has (List.map (\key -> Selector.containing [ Selector.tag "kbd", Selector.containing [ Selector.text key ] ]) keys)
                                    )
                            )
                            >> (\expectations -> Expect.all expectations (ProgramTest.createElement { init = Main.init, update = Main.update, view = Main.view } |> ProgramTest.start (flags platform)))
                in
                Expect.all
                    [ \_ ->
                        tips "Mac"
                            [ ( "No camera", [ "⌥", "C" ] )
                            , ( "No microphone", [ "⌥", "M" ] )
                            , ( "Share a tab", [ "⌥", "S" ] )
                            , ( "Tap tempo", [ "⌥", "T" ] )
                            , ( "Render", [ "⌘", "↵" ] )
                            , ( "Keyboard shortcuts", [ "⌘", "K" ] )
                            ]
                    , \_ ->
                        tips "Other"
                            [ ( "No camera", [ "Alt", "C" ] )
                            , ( "Render", [ "Ctrl", "↵" ] )
                            , ( "Keyboard shortcuts", [ "Ctrl", "K" ] )
                            ]
                    ]
                    ()
        , test "the keyboard button opens the shortcuts until they are closed" <|
            \_ ->
                start
                    |> ProgramTest.ensureViewHasNot [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" "") ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Keyboard shortcuts") ]) Event.click
                    |> ProgramTest.ensureViewHas [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" ""), Selector.containing [ Selector.text "Render the shader" ] ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "data-slot" "dialog-close") ]) Event.click
                    |> ProgramTest.expectViewHasNot [ Selector.id "shortcuts", Selector.attribute (Html.Attributes.attribute "open" "") ]
        ]


interop : List ( String, Encode.Value ) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
interop fields =
    ProgramTest.update (Main.GotInterop (Decode.decodeValue (TsDecode.decoder Interop.interop.toElm) (Encode.object fields)))


flags : String -> Encode.Value
flags platform =
    Encode.object [ ( "platform", Encode.string platform ) ]


keydown : List ( String, Encode.Value ) -> ( String, Encode.Value )
keydown fields =
    Event.custom "keydown"
        (Encode.object
            ([ ( "metaKey", Encode.bool False )
             , ( "ctrlKey", Encode.bool False )
             , ( "altKey", Encode.bool False )
             , ( "shiftKey", Encode.bool False )
             , ( "repeat", Encode.bool False )
             , ( "key", Encode.string "" )
             , ( "code", Encode.string "" )
             , ( "timeStamp", Encode.float 0 )
             ]
                ++ fields
            )
        )


plain : String -> List ( String, Encode.Value )
plain key =
    [ ( "key", Encode.string key ) ]


command : String -> List ( String, Encode.Value )
command key =
    [ ( "metaKey", Encode.bool True ), ( "key", Encode.string key ) ]


option : String -> List ( String, Encode.Value )
option code =
    [ ( "altKey", Encode.bool True ), ( "code", Encode.string code ), ( "key", Encode.string "®" ) ]


editing : String -> Int -> Int -> ( String, Encode.Value )
editing value from to =
    ( "target", Encode.object [ ( "value", Encode.string value ), ( "selectionStart", Encode.int from ), ( "selectionEnd", Encode.int to ) ] )


press : List ( String, Encode.Value ) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
press fields =
    ProgramTest.simulateDomEvent identity (keydown fields)


decoded : String -> List ( String, Encode.Value ) -> Result () Main.Msg
decoded platform fields =
    Main.view (Tuple.first (Main.init (flags platform)))
        |> Query.fromHtml
        |> Event.simulate (keydown fields)
        |> Event.toResult
        |> Result.mapError (\_ -> ())


fault : Int -> Int -> Int -> Encode.Value
fault line from to =
    Encode.object [ ( "line", Encode.int line ), ( "start", Encode.int from ), ( "end", Encode.int to ) ]


asked : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
asked =
    start
        |> signIn
        |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nc")
        |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
        |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "a\nb\nc" ), ( "pipeline", Encode.null ) ]
        |> ProgramTest.update (Main.AskPressed { prompt = Just "x", code = "a\nb\nc" })


answered : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
answered =
    ProgramTest.update (Main.GotPatches (Ok [ { from = { line = 2, column = 1 }, to = { line = 2, column = 2 }, text = "x" } ]))
        >> ProgramTest.update Main.PatchesPlaced


patched : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
patched =
    answered asked


good : String
good =
    "@group(0) @binding(1) var cam: texture_external; // @cam.frame"


restored : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
restored =
    start
        |> stored "editor.draft" "draft"
        |> stored "editor.good" good
        |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
        |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string good ), ( "pipeline", Encode.null ) ]


camera : Query.Single Main.Msg -> Expect.Expectation
camera =
    Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "No camera") ] >> Query.has [ Selector.class "text-yellow-400" ]


signIn : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
signIn =
    ProgramTest.update Main.OpenAiPressed
        >> ProgramTest.update (Main.GotCode (Ok { id = "id", user = "ABCD-EFGH", interval = 5 }))
        >> ProgramTest.update Main.CodePressed
        >> ProgramTest.update (Main.Polled (Ok (Just { code = "code", verifier = "verifier" })))
        >> ProgramTest.update (Main.GotSession (Ok { access = "access", refresh = "refresh", account = "account", expires = Time.millisToPosix 0 }))
        >> ProgramTest.update (Main.GotModels (Ok [ first, second ]))


first : Codex.Model
first =
    { slug = "first", name = "First", efforts = [], effort = Nothing, fastest = Codex.Standard }


second : Codex.Model
second =
    { slug = "second", name = "Second", efforts = [], effort = Nothing, fastest = Codex.Standard }
