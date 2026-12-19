module MainTest exposing (suite)

import Codex
import Expect
import Html.Attributes
import InteropDefinitions as Interop
import Json.Decode as Decode
import Json.Encode as Encode
import Main
import ProgramTest exposing (ProgramTest)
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
        |> ProgramTest.start Encode.null


suite : Test
suite =
    describe "Main"
        [ test "starts signed out of Open AI" <|
            \_ ->
                start
                    |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.containing [ Selector.text "Open AI" ] ]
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
                    |> interop [ ( "tag", Encode.string "CompileShaderErr" ), ( "code", Encode.string "broken" ), ( "error", Encode.string "no" ) ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "fixed")
                    |> interop [ ( "tag", Encode.string "CompileShaderOk" ), ( "code", Encode.string "fixed" ), ( "pipeline", Encode.null ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "ok") ]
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
                    |> interop [ ( "tag", Encode.string "ListDevicesOk" ), ( "kind", Encode.string "Cam" ), ( "devices", Encode.list Encode.object [ [ ( "id", Encode.string "a" ), ( "label", Encode.string "A" ) ] ] ) ]
                    |> interop [ ( "tag", Encode.string "AcquireCamOk" ), ( "device", Encode.string "a" ), ( "cam", Encode.null ) ]
                    |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "ok") ]
                    |> interop [ ( "tag", Encode.string "CamLost" ), ( "device", Encode.string "a" ) ]
                    |> ProgramTest.expectViewHas [ Selector.attribute (Html.Attributes.attribute "aria-label" "cam: The device was disconnected.") ]
        , test "command D on a selection marks its next occurrence" <|
            \_ ->
                start
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) (Event.input "a b a")
                    |> ProgramTest.ensureViewHasNot [ Selector.id "cursor" ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ])
                        (Event.custom "keydown"
                            (Encode.object
                                [ ( "metaKey", Encode.bool True )
                                , ( "key", Encode.string "d" )
                                , ( "target", Encode.object [ ( "value", Encode.string "a b a" ), ( "selectionStart", Encode.int 0 ), ( "selectionEnd", Encode.int 1 ) ] )
                                ]
                            )
                        )
                    |> ProgramTest.ensureViewHas [ Selector.id "cursor", Selector.containing [ Selector.text "a" ] ]
                    |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "editor" ]) Event.mouseDown
                    |> ProgramTest.expectViewHasNot [ Selector.id "cursor" ]
        , test "the status bar items have a tooltip with their label and shortcut" <|
            \_ ->
                start
                    |> Expect.all
                        (List.map
                            (\( label, keys ) ->
                                ProgramTest.expectView
                                    (Query.findAll [ Selector.attribute (Html.Attributes.attribute "role" "tooltip"), Selector.containing [ Selector.text label ] ]
                                        >> Query.first
                                        >> Query.has (List.map (\key -> Selector.containing [ Selector.tag "kbd", Selector.containing [ Selector.text key ] ]) keys)
                                    )
                            )
                            [ ( "no camera", [ "Right ⌥", "C" ] )
                            , ( "no microphone", [ "Right ⌥", "M" ] )
                            , ( "share a tab", [ "Right ⌥", "T" ] )
                            , ( "Render", [ "⌘", "↵" ] )
                            , ( "Keyboard shortcuts", [ "⌘", "K" ] )
                            ]
                        )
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
