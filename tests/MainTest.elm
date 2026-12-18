module MainTest exposing (suite)

import Html.Attributes
import Json.Encode as Encode
import Main
import ProgramTest exposing (ProgramTest)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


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
        ]
