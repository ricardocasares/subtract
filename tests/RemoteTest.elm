module RemoteTest exposing (suite)

import Expect
import Remote
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Remote"
        [ test "signals survive the wire" <|
            \_ ->
                let
                    signals =
                        [ Remote.Tap 1234.5
                        , Remote.Flip 9
                        , Remote.Flip 0
                        , Remote.Press 1 4 { x = 0.25, y = 0.75, held = True }
                        , Remote.Slide 9 0.5
                        , Remote.CameraOn
                        , Remote.CameraOff
                        ]
                in
                List.map (Remote.encode >> Remote.decode) signals
                    |> Expect.equal (List.map Just signals)
        , test "anything else is not a signal" <|
            \_ ->
                List.map Remote.decode [ "", "{}", "{\"tag\":\"Flip\"}", "{\"tag\":\"Reboot\"}" ]
                    |> Expect.equal [ Nothing, Nothing, Nothing, Nothing ]
        ]
