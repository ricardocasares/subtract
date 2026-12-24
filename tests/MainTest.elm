module MainTest exposing (suite)

import Browser.Events
import Codex
import Dict
import Expect
import Html.Attributes
import InteropDefinitions as Interop
import Json.Decode as Decode
import Json.Encode as Encode
import Main
import ProgramTest exposing (ProgramTest)
import Remote
import Set
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import TsJson.Decode as TsDecode
import Url


start : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
start =
    opened "Mac" "/"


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
        , test "option with a digit from 0 to 4 flips its switch" <|
            \_ ->
                start
                    |> press (option "Digit1")
                    |> press (option "Digit3")
                    |> press (option "Digit3")
                    |> press (option "Digit0")
                    |> ProgramTest.expectModel (\model -> Expect.equal [ 0, 1 ] (Set.toList model.switches))
        , test "option with a digit above 4 is not a shortcut" <|
            \_ ->
                Expect.equal (Err ()) (decoded "Mac" (option "Digit5"))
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
                                (Query.children []
                                    >> Query.first
                                    >> Event.simulate (keydown tab)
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
        , test "escape cancels while the canvas is captured, and the late capture asks nothing" <|
            \_ ->
                capturing identity
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Asking Open AI…") ]
                    |> press (plain "Escape")
                    |> interop [ ( "tag", Encode.string "CaptureOk" ), ( "image", Encode.string "data:image/jpeg;base64,eA==" ) ]
                    |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "aria-label" "Asking Open AI…") ]
        , test "Open AI is asked once the canvas is captured" <|
            \_ ->
                capturing identity
                    |> refusal
                    |> ProgramTest.ensureViewHasNot [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: no") ]
                    |> interop [ ( "tag", Encode.string "CaptureOk" ), ( "image", Encode.string "data:image/jpeg;base64,eA==" ) ]
                    |> refusal
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: no") ]
        , test "Open AI is asked when the canvas can't be captured" <|
            \_ ->
                capturing identity
                    |> interop [ ( "tag", Encode.string "CaptureErr" ), ( "error", Encode.string "lost" ) ]
                    |> refusal
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: no") ]
        , test "Open AI is asked when there is nothing to draw" <|
            \_ ->
                capturing identity
                    |> ProgramTest.update (Main.Ticked 16)
                    |> refusal
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: no") ]
        , test "a model that sees no images is asked without a capture" <|
            \_ ->
                capturing (ProgramTest.update (Main.ModelPicked second))
                    |> refusal
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open AI: no") ]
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
                    |> ProgramTest.update (Main.SignInMsg (Main.GotSession (Ok { access = "access", refresh = "refresh", account = "account", expires = Time.millisToPosix 0 })))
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
                                (Query.children []
                                    >> Query.first
                                    >> Event.simulate (keydown (plain key))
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
        , test "an opened folder finds the shaders in it and its folders, and a picked one goes in the editor and is rendered" <|
            \_ ->
                mounted
                    |> ProgramTest.ensureView (Query.find [ Selector.id "finder" ] >> Query.has [ Selector.attribute (Html.Attributes.attribute "open" ""), Selector.text "a.wgsl", Selector.text "b.wgsl", Selector.text "nested/" ])
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> picked "b.wgsl"
                    |> read "nested/b.wgsl" "code"
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "code") ]
                    |> ProgramTest.ensureView (Query.find [ Selector.id "folder" ] >> Query.has [ Selector.text "nested/b.wgsl" ])
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "code" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Shader running") ]
        , test "a file read after another one was picked is dropped" <|
            \_ ->
                mounted
                    |> picked "a.wgsl"
                    |> picked "b.wgsl"
                    |> read "a.wgsl" "late"
                    |> ProgramTest.expectViewHasNot [ Selector.id "editor", Selector.attribute (Html.Attributes.value "late") ]
        , test "a file that cannot be read is reported and leaves the editor alone" <|
            \_ ->
                mounted
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "kept")
                    |> picked "a.wgsl"
                    |> interop [ ( "tag", Encode.string "ReadFileErr" ), ( "name", Encode.string "a.wgsl" ), ( "error", Encode.string "gone" ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "a.wgsl: gone") ]
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "kept") ]
        , test "a file that cannot be read leaves the open one open" <|
            \_ ->
                mounted
                    |> picked "a.wgsl"
                    |> read "a.wgsl" "code"
                    |> picked "b.wgsl"
                    |> interop [ ( "tag", Encode.string "ReadFileErr" ), ( "name", Encode.string "nested/b.wgsl" ), ( "error", Encode.string "gone" ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "nested/b.wgsl: gone") ]
                    |> ProgramTest.expectView (Query.find [ Selector.id "folder" ] >> Query.has [ Selector.text "a.wgsl" ])
        , test "an edit after a file could not be read still goes to the draft" <|
            \_ ->
                let
                    typed =
                        ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "kept")
                in
                start
                    |> typed
                    |> ProgramTest.expectLastEffect
                        (\drafted ->
                            mounted
                                |> picked "a.wgsl"
                                |> interop [ ( "tag", Encode.string "ReadFileErr" ), ( "name", Encode.string "a.wgsl" ), ( "error", Encode.string "gone" ) ]
                                |> typed
                                |> ProgramTest.expectLastEffect (Expect.equal drafted)
                        )
        , test "an edit that cannot be saved to its file is reported until one is" <|
            \_ ->
                mounted
                    |> picked "a.wgsl"
                    |> read "a.wgsl" "code"
                    |> interop [ ( "tag", Encode.string "WriteFileErr" ), ( "name", Encode.string "a.wgsl" ), ( "error", Encode.string "denied" ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "a.wgsl: denied") ]
                    |> interop [ ( "tag", Encode.string "WriteFileOk" ), ( "name", Encode.string "a.wgsl" ) ]
                    |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "aria-label" "a.wgsl: denied") ]
        , test "option + N starts a new shader that leaves the open file alone, until it is saved as one" <|
            \_ ->
                mounted
                    |> picked "a.wgsl"
                    |> read "a.wgsl" "code"
                    |> ProgramTest.ensureView (\_ -> Expect.equal (Ok Main.NewPressed) (decoded "Mac" (option "KeyN")))
                    |> ProgramTest.update Main.NewPressed
                    |> ProgramTest.ensureView (Query.find [ Selector.id "folder" ] >> Query.hasNot [ Selector.text "a.wgsl" ])
                    |> kept "new.wgsl" True
                    |> ProgramTest.ensureView (Query.find [ Selector.id "folder" ] >> Query.has [ Selector.text "new.wgsl" ])
                    |> ProgramTest.update Main.FilesPressed
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "role" "option"), Selector.containing [ Selector.text "new.wgsl" ] ]
        , test "a new shader saved without a folder is named in the status bar, and a failed edit of it is reported" <|
            \_ ->
                start
                    |> kept "new.wgsl" False
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open a folder"), Selector.containing [ Selector.text "new.wgsl" ] ]
                    |> interop [ ( "tag", Encode.string "WriteFileErr" ), ( "name", Encode.string "new.wgsl" ), ( "error", Encode.string "denied" ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "new.wgsl: denied") ]
        , test "a folder opened after a shader was saved leaves it open" <|
            \_ ->
                start
                    |> kept "new.wgsl" False
                    |> interop [ ( "tag", Encode.string "AcquireFolderOk" ), ( "folder", Encode.null ), ( "name", Encode.string "shaders" ) ]
                    |> listed [ "a.wgsl" ]
                    |> ProgramTest.expectView (Query.find [ Selector.id "folder" ] >> Query.has [ Selector.text "new.wgsl" ])
        , test "a folder picker that fails is reported, a cancelled one is not" <|
            \_ ->
                start
                    |> interop [ ( "tag", Encode.string "AcquireFolderErr" ), ( "cause", Encode.object [ ( "tag", Encode.string "Cancelled" ) ] ) ]
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Compiling the shader…") ]
                    |> interop [ ( "tag", Encode.string "AcquireFolderErr" ), ( "cause", Encode.object [ ( "tag", Encode.string "PickerFailed" ), ( "error", Encode.string "no" ) ] ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Folder: no") ]
        , test "command P finds a shader by some of its letters, and the arrows and enter open one" <|
            \_ ->
                let
                    chosen name =
                        ProgramTest.ensureView (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-selected" "true") ] >> Query.has [ Selector.text name ])

                    shut =
                        ProgramTest.ensureViewHasNot [ Selector.id "finder", Selector.attribute (Html.Attributes.attribute "open" "") ]
                in
                mounted
                    |> press (command "p")
                    |> shut
                    |> press (command "p")
                    |> chosen "a.wgsl"
                    |> press (plain "ArrowDown")
                    |> press (plain "ArrowDown")
                    |> chosen "b.wgsl"
                    |> press (plain "ArrowUp")
                    |> chosen "a.wgsl"
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Search shaders") ]) (Event.input "NB")
                    |> chosen "b.wgsl"
                    |> ProgramTest.ensureViewHasNot [ Selector.attribute (Html.Attributes.attribute "role" "option"), Selector.containing [ Selector.text "a.wgsl" ] ]
                    |> press (plain "Enter")
                    |> shut
                    |> read "nested/b.wgsl" "code"
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "code") ]
        , test "the finder keeps the editor's shortcuts out" <|
            \_ ->
                mounted
                    |> ProgramTest.expectView
                        (\view ->
                            [ command "k", command "e", option "KeyR" ]
                                |> List.map (\fields -> Event.simulate (keydown fields) view |> Event.toResult |> Result.mapError (\_ -> ()))
                                |> Expect.equal [ Err (), Err (), Err () ]
                        )
        , test "a remembered file is reopened and rendered, even when it is read before the GPU starts" <|
            \_ ->
                start
                    |> stored "editor.good" good
                    |> reopened "nested/b.wgsl" "code"
                    |> ProgramTest.ensureViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "code") ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open a folder"), Selector.containing [ Selector.text "nested/b.wgsl" ] ]
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string good ), ( "pipeline", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "code" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectView (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Render") ] >> Query.has [ Selector.disabled True ])
        , test "a remembered file waits to be allowed again, then replaces the demo" <|
            \_ ->
                start
                    |> interop [ ( "tag", Encode.string "RecallFileErr" ), ( "cause", Encode.object [ ( "tag", Encode.string "Ungranted" ), ( "name", Encode.string "a.wgsl" ) ] ) ]
                    |> ProgramTest.ensureViewHasNot [ Selector.id "editor", Selector.attribute (Html.Attributes.value "code") ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Reopen a.wgsl") ]) Event.click
                    |> reopened "a.wgsl" "code"
                    |> ProgramTest.ensureViewHasNot [ Selector.attribute (Html.Attributes.attribute "aria-label" "Reopen a.wgsl") ]
                    |> ProgramTest.expectViewHas [ Selector.id "editor", Selector.attribute (Html.Attributes.value "code") ]
        , test "a remembered file that is gone is reported, and no remembered file is not" <|
            \_ ->
                start
                    |> interop [ ( "tag", Encode.string "RecallFileErr" ), ( "cause", Encode.object [ ( "tag", Encode.string "Unremembered" ) ] ) ]
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Compiling the shader…") ]
                    |> interop [ ( "tag", Encode.string "RecallFileErr" ), ( "cause", Encode.object [ ( "tag", Encode.string "Unreadable" ), ( "name", Encode.string "a.wgsl" ), ( "error", Encode.string "gone" ) ] ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "a.wgsl: gone") ]
        , test "a remembered folder that is allowed opens without a file" <|
            \_ ->
                recalled
                    |> listed [ "a.wgsl" ]
                    |> ProgramTest.expectView (Query.find [ Selector.id "folder" ] >> Query.has [ Selector.text "shaders" ])
        , test "a remembered folder waits to be allowed again, and one that is refused is let go" <|
            \_ ->
                recalled
                    |> denied
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Reopen shaders") ]) Event.click
                    |> denied
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open a folder") ]
        , test "a remembered folder that is gone is reported" <|
            \_ ->
                recalled
                    |> interop [ ( "tag", Encode.string "ListFolderErr" ), ( "name", Encode.string "shaders" ), ( "cause", Encode.object [ ( "tag", Encode.string "AccessFailed" ), ( "error", Encode.string "gone" ) ] ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Folder: gone") ]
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
                            >> (\expectations -> Expect.all expectations (opened platform "/"))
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
        , test "the phone button shows the code to enter on the remote" <|
            \_ ->
                start
                    |> ProgramTest.update (Main.Dialed (Time.millisToPosix 81234))
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open /r/1234 on your phone") ]
        , test "a pairing for another code is not kept" <|
            \_ ->
                start
                    |> ProgramTest.update (Main.Dialed (Time.millisToPosix 81234))
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "9999" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open /r/1234 on your phone") ]
        , test "a paired remote flips the switches 0 to 4" <|
            \_ ->
                paired
                    |> signalled (Remote.Flip 3)
                    |> signalled (Remote.Flip 0)
                    |> ProgramTest.expectModel (\model -> Expect.equal (Set.fromList [ 0, 3 ]) model.switches)
        , test "a paired remote taps the tempo" <|
            \_ ->
                List.foldl (\at -> signalled (Remote.Tap at)) paired [ 0, 500, 1000 ]
                    |> ProgramTest.expectModel (\model -> Expect.within (Expect.Absolute 0.01) 120 model.tap.bpm)
        , test "a paired remote moves its pads and sliders" <|
            \_ ->
                paired
                    |> signalled (Remote.Press 1 { x = 0.25, y = 0.75, held = True })
                    |> signalled (Remote.Slide 4 0.5)
                    |> ProgramTest.expectModel
                        (\model ->
                            Expect.equal ( Dict.toList model.pads, Dict.toList model.sliders )
                                ( [ ( 1, { x = 0.25, y = 0.75, held = True } ) ], [ ( 4, 0.5 ) ] )
                        )
        , test "signals are ignored once the remote is lost" <|
            \_ ->
                paired
                    |> lost
                    |> signalled (Remote.Flip 3)
                    |> ProgramTest.expectModel (\model -> Expect.equal Set.empty model.switches)
        , test "a lost remote is awaited under the same code until it is back" <|
            \_ ->
                paired
                    |> lost
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open /r/1234 on your phone") ]
                    |> refused
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open /r/1234 on your phone") ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Unpair the phone remote") ]
        , test "a lost remote lets go of its pads" <|
            \_ ->
                paired
                    |> signalled (Remote.Press 1 { x = 0.25, y = 0.75, held = True })
                    |> lost
                    |> ProgramTest.expectModel (\model -> Expect.equal [ ( 1, { x = 0.25, y = 0.75, held = False } ) ] (Dict.toList model.pads))
        , test "an editor opened on a code offers it to the remote" <|
            \_ ->
                opened "Mac" "/1234"
                    |> refused
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Open /r/1234 on your phone") ]
        , test "anything but four digits is not a code" <|
            \_ ->
                Expect.all
                    [ \_ -> opened "Mac" "/123" |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Pair a phone remote") ]
                    , \_ -> opened "Mac" "/r/12345" |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Pair a phone remote") ]
                    ]
                    ()
        , test "a remote opened on a code links without dialing" <|
            \_ ->
                opened "Mac" "/r/1234/"
                    |> ProgramTest.ensureViewHas [ Selector.text "Linking" ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Tap") ]
        , test "a remote that loses the editor keeps asking for it with its code" <|
            \_ ->
                linked
                    |> lost
                    |> ProgramTest.ensureViewHas [ Selector.text "Linking" ]
                    |> refused
                    |> ProgramTest.ensureViewHas [ Selector.text "Linking" ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Tap") ]
        , test "a remote that finds no editor waits to be tapped or shown" <|
            \_ ->
                let
                    parked =
                        List.foldl (always refused) (lost linked) (List.range 0 120)
                            |> ProgramTest.ensureViewHas [ Selector.text "No remote is waiting with that code." ]
                in
                Expect.all
                    [ \_ -> parked |> keyed "Try 1234 again" |> ProgramTest.expectViewHas [ Selector.text "Linking" ]
                    , \_ -> parked |> ProgramTest.update (Main.RemoteMsg (Remote.VisibilityChanged Browser.Events.Visible)) |> ProgramTest.expectViewHas [ Selector.text "Linking" ]
                    , \_ -> parked |> keyed "Clear" |> ProgramTest.expectViewHas [ Selector.text "····" ]
                    ]
                    ()
        , test "a linking remote shows its code and nothing to press" <|
            \_ ->
                linked
                    |> lost
                    |> ProgramTest.expectView
                        (Expect.all
                            [ Query.has [ Selector.text "1234" ]
                            , Query.has [ Selector.text "Open /1234 on your computer" ]
                            , Query.findAll [ Selector.tag "button" ] >> Query.count (Expect.equal 0)
                            ]
                        )
        , test "a remote that was filming films again once the editor is back" <|
            \_ ->
                linked
                    |> keyed "Start the camera"
                    |> interop [ ( "tag", Encode.string "AcquireRemoteCamOk" ) ]
                    |> lost
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.all [ Selector.attribute (Html.Attributes.attribute "aria-label" "Start the camera"), Selector.class "animate-pulse" ] ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteCamOk" ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Stop the camera") ]
        , test "a shader with the remote's camera asks for it until the remote films" <|
            \_ ->
                let
                    filmed =
                        "@group(0) @binding(1) var phone: texture_external; // @remote.frame"

                    hint label =
                        ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" label) ]
                in
                start
                    |> stored "editor.draft" filmed
                    |> stored "editor.good" filmed
                    |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string filmed ), ( "pipeline", Encode.null ) ]
                    |> hint "Pair a phone remote"
                    |> ProgramTest.update (Main.Dialed (Time.millisToPosix 81234))
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> hint "Start the camera on the phone remote"
                    |> signalled Remote.CameraOn
                    |> hint "Shader running"
                    |> signalled Remote.CameraOff
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Start the camera on the phone remote") ]
        , test "the remote's camera button films once the phone allows it" <|
            \_ ->
                List.foldl keyed phone [ "Digit 1", "Digit 2", "Digit 3", "Digit 4" ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> keyed "Start the camera"
                    |> interop [ ( "tag", Encode.string "AcquireRemoteCamErr" ), ( "error", Encode.string "The camera needs HTTPS." ) ]
                    |> ProgramTest.ensureViewHas [ Selector.text "Camera: The camera needs HTTPS." ]
                    |> keyed "Start the camera"
                    |> interop [ ( "tag", Encode.string "AcquireRemoteCamOk" ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "Stop the camera") ]
        , test "the remote joins after four digits, then lights the switches the editor reports" <|
            \_ ->
                phone
                    |> keyed "Digit 1"
                    |> keyed "Digit 2"
                    |> keyed "Digit 3"
                    |> ProgramTest.ensureViewHas [ Selector.text "123·" ]
                    |> keyed "Digit 4"
                    |> ProgramTest.ensureViewHas [ Selector.text "Linking" ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> interop [ ( "tag", Encode.string "RemoteReceived" ), ( "text", Encode.string (Remote.echo { bpm = 140, switches = Set.singleton 2, used = { switches = Set.singleton 2, sliders = Set.empty, pads = Set.empty } }) ) ]
                    |> ProgramTest.expectView
                        (Expect.all
                            [ Query.has [ Selector.text "140" ]
                            , Query.has [ Selector.attribute (Html.Attributes.attribute "aria-label" "Switch 2 on") ]
                            , Query.has [ Selector.all [ Selector.attribute (Html.Attributes.attribute "aria-label" "Switch 2 on"), Selector.disabled False ] ]
                            , Query.has [ Selector.all [ Selector.attribute (Html.Attributes.attribute "aria-label" "Switch 1 off"), Selector.disabled True ] ]
                            , Query.has [ Selector.attribute (Html.Attributes.attribute "aria-label" "Tap") ]
                            ]
                        )
        , test "the remote only enables the sliders and the pad the shader uses" <|
            \_ ->
                let
                    has label attribute =
                        Query.has [ Selector.all [ Selector.attribute (Html.Attributes.attribute "aria-label" label), attribute ] ]

                    off =
                        Selector.attribute (Html.Attributes.attribute "aria-disabled" "true")

                    on =
                        Selector.attribute (Html.Attributes.attribute "aria-disabled" "false")
                in
                List.foldl keyed phone [ "Digit 1", "Digit 2", "Digit 3", "Digit 4" ]
                    |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]
                    |> ProgramTest.ensureView (Query.findAll [ off ] >> Query.count (Expect.equal 6))
                    |> ProgramTest.ensureView (has "Pad" off)
                    |> interop
                        [ ( "tag", Encode.string "RemoteReceived" )
                        , ( "text"
                          , Encode.string
                                (Remote.echo
                                    { bpm = 128
                                    , switches = Set.empty
                                    , used = { switches = Set.empty, sliders = Set.singleton 3, pads = Set.singleton 1 }
                                    }
                                )
                          )
                        ]
                    |> ProgramTest.expectView (Expect.all [ has "Slider 3" on, has "Slider 0" off, has "Pad" on ])
        ]


interop : List ( String, Encode.Value ) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
interop fields =
    ProgramTest.update (Main.GotInterop (Decode.decodeValue (TsDecode.decoder Interop.interop.toElm) (Encode.object fields)))


flags : String -> Encode.Value
flags platform =
    Encode.object [ ( "platform", Encode.string platform ) ]


opened : String -> String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
opened platform path =
    ProgramTest.createApplication
        { init = \saved url () -> Main.init saved url Nothing
        , update = Main.update
        , view = \model -> { title = "", body = [ Main.view model ] }
        , onUrlRequest = Main.LinkClicked
        , onUrlChange = always Main.UrlChanged
        }
        |> ProgramTest.withBaseUrl ("https://subtract.test" ++ path)
        |> ProgramTest.start (flags platform)


paired : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
paired =
    start
        |> ProgramTest.update (Main.Dialed (Time.millisToPosix 81234))
        |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]


signalled : Remote.Signal -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
signalled signal =
    interop [ ( "tag", Encode.string "RemoteReceived" ), ( "text", Encode.string (Remote.encode signal) ) ]


lost : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
lost =
    interop [ ( "tag", Encode.string "RemoteLost" ), ( "code", Encode.string "1234" ) ]


refused : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
refused =
    interop [ ( "tag", Encode.string "AcquireRemoteErr" ), ( "code", Encode.string "1234" ), ( "error", Encode.string "No remote is waiting with that code." ) ]


linked : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
linked =
    List.foldl keyed phone [ "Digit 1", "Digit 2", "Digit 3", "Digit 4" ]
        |> interop [ ( "tag", Encode.string "AcquireRemoteOk" ), ( "code", Encode.string "1234" ), ( "peer", Encode.null ) ]


phone : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
phone =
    opened "Mac" "/r"


keyed : String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
keyed label =
    ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" label) ])
        (Event.custom "pointerdown" (Encode.object [ ( "timeStamp", Encode.float 0 ) ]))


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
    ProgramTest.simulateDomEvent (Query.children [] >> Query.first) (keydown fields)


decoded : String -> List ( String, Encode.Value ) -> Result () Main.Msg
decoded platform fields =
    Main.view (Tuple.first (Main.init (flags platform) { protocol = Url.Https, host = "subtract.test", port_ = Nothing, path = "/", query = Nothing, fragment = Nothing } Nothing))
        |> Query.fromHtml
        |> Event.simulate (keydown fields)
        |> Event.toResult
        |> Result.mapError (\_ -> ())


fault : Int -> Int -> Int -> Encode.Value
fault line from to =
    Encode.object [ ( "line", Encode.int line ), ( "start", Encode.int from ), ( "end", Encode.int to ) ]


asked : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
asked =
    capturing identity
        |> interop [ ( "tag", Encode.string "CaptureOk" ), ( "image", Encode.string "data:image/jpeg;base64,eA==" ) ]


capturing : (ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
capturing prepare =
    start
        |> signIn
        |> prepare
        |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a\nb\nc")
        |> interop [ ( "tag", Encode.string "AcquireGpuOk" ), ( "gpu", Encode.null ) ]
        |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "a\nb\nc" ), ( "pipeline", Encode.null ) ]
        |> ProgramTest.update (Main.AskPressed { prompt = Just "x", code = "a\nb\nc" })


answered : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
answered =
    ProgramTest.update (Main.GotPatches (Ok [ { from = { line = 2, column = 1 }, to = { line = 2, column = 2 }, text = "x" } ]))
        >> ProgramTest.update Main.PatchesPlaced


refusal : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
refusal =
    ProgramTest.update (Main.GotPatches (Err "no"))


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


mounted : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
mounted =
    start
        |> interop [ ( "tag", Encode.string "AcquireFolderOk" ), ( "folder", Encode.null ), ( "name", Encode.string "shaders" ) ]
        |> listed [ "a.wgsl", "nested/b.wgsl" ]


recalled : ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
recalled =
    start
        |> interop [ ( "tag", Encode.string "RecallFolderOk" ), ( "folder", Encode.null ), ( "name", Encode.string "shaders" ) ]


listed : List String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
listed files =
    interop [ ( "tag", Encode.string "ListFolderOk" ), ( "name", Encode.string "shaders" ), ( "files", Encode.list Encode.string files ) ]


denied : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
denied =
    interop [ ( "tag", Encode.string "ListFolderErr" ), ( "name", Encode.string "shaders" ), ( "cause", Encode.object [ ( "tag", Encode.string "Denied" ) ] ) ]


kept : String -> Bool -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
kept name inside =
    interop [ ( "tag", Encode.string "SaveFileOk" ), ( "file", Encode.null ), ( "name", Encode.string name ), ( "inside", Encode.bool inside ) ]


reopened : String -> String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
reopened name text =
    interop [ ( "tag", Encode.string "RecallFileOk" ), ( "file", Encode.null ), ( "name", Encode.string name ), ( "text", Encode.string text ) ]


picked : String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
picked name =
    ProgramTest.update Main.FilesPressed
        >> ProgramTest.simulateDomEvent (Query.find [ Selector.attribute (Html.Attributes.attribute "role" "option"), Selector.containing [ Selector.text name ] ]) Event.click


read : String -> String -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
read name text =
    interop [ ( "tag", Encode.string "ReadFileOk" ), ( "file", Encode.null ), ( "name", Encode.string name ), ( "text", Encode.string text ) ]


camera : Query.Single Main.Msg -> Expect.Expectation
camera =
    Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "No camera") ] >> Query.has [ Selector.class "text-yellow-400" ]


signIn : ProgramTest Main.Model Main.Msg (Cmd Main.Msg) -> ProgramTest Main.Model Main.Msg (Cmd Main.Msg)
signIn =
    ProgramTest.update Main.OpenAiPressed
        >> ProgramTest.update (Main.SignInMsg (Main.GotCode (Ok { id = "id", user = "ABCD-EFGH", interval = 5 })))
        >> ProgramTest.update (Main.SignInMsg Main.CodePressed)
        >> ProgramTest.update (Main.SignInMsg (Main.Polled (Ok (Just { code = "code", verifier = "verifier" }))))
        >> ProgramTest.update (Main.SignInMsg (Main.GotSession (Ok { access = "access", refresh = "refresh", account = "account", expires = Time.millisToPosix 0 })))
        >> ProgramTest.update (Main.SignInMsg (Main.GotModels (Ok [ first, second ])))


first : Codex.Model
first =
    { slug = "first", name = "First", efforts = [], effort = Nothing, fastest = Codex.Standard, vision = Codex.Sighted }


second : Codex.Model
second =
    { slug = "second", name = "Second", efforts = [], effort = Nothing, fastest = Codex.Standard, vision = Codex.Blind }
