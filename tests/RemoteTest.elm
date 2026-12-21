module RemoteTest exposing (suite)

import Dict
import Expect
import Remote
import Set
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Remote"
        [ test "signals survive the wire" <|
            \_ ->
                let
                    signals =
                        [ Remote.Tap 1234.5
                        , Remote.Flip 4
                        , Remote.Flip 0
                        , Remote.Press 1 { x = 0.25, y = 0.75, held = True }
                        , Remote.Slide 4 0.5
                        , Remote.CameraOn
                        , Remote.CameraOff
                        ]
                in
                List.map (Remote.encode >> Remote.decode) signals
                    |> Expect.equal (List.map Just signals)
        , test "the pad follows two fingers and ignores a third" <|
            \_ ->
                let
                    start =
                        Tuple.first (Remote.init Nothing)

                    echo =
                        start.echo

                    used =
                        echo.used

                    touch pointer x model =
                        Tuple.first (Remote.update Nothing (Remote.PadTouched pointer { x = x, y = 0.5 }) model)

                    lift pointer model =
                        Tuple.first (Remote.update Nothing (Remote.PadReleased pointer) model)
                in
                { start | echo = { echo | used = { used | pads = Set.fromList [ 0, 1 ] } } }
                    |> touch 7 0.1
                    |> touch 9 0.2
                    |> touch 11 0.3
                    |> touch 9 0.4
                    |> lift 7
                    |> touch 11 0.5
                    |> .pads
                    |> Dict.toList
                    |> Expect.equal
                        [ ( 0, { x = 0.5, y = 0.5, held = True } )
                        , ( 1, { x = 0.4, y = 0.5, held = True } )
                        ]
        , test "anything else is not a signal" <|
            \_ ->
                List.map Remote.decode [ "", "{}", "{\"tag\":\"Flip\"}", "{\"tag\":\"Reboot\"}" ]
                    |> Expect.equal [ Nothing, Nothing, Nothing, Nothing ]
        ]
