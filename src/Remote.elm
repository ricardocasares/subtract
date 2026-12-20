module Remote exposing (Camera, Echo, Link, Model, Msg(..), Signal(..), Touch, decode, echo, encode, init, update, view)

import Dict exposing (Dict)
import Html exposing (Html, button, div, p, span, text)
import Html.Attributes exposing (attribute, class, classList, disabled, style, type_)
import Html.Events exposing (on)
import Html.Keyed
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as Decode
import Json.Encode as Encode
import Phosphor
import Set exposing (Set)



-- WIRE


type Signal
    = Tap Float
    | Flip Int
    | Invert
    | Press Int Touch
    | Slide Int Float
    | CameraOn
    | CameraOff


type alias Touch =
    { x : Float, y : Float, held : Bool }


type alias Echo =
    { bpm : Float, switches : Set Int }


encode : Signal -> String
encode signal =
    Encode.encode 0
        (Encode.object
            (case signal of
                Tap at ->
                    [ ( "tag", Encode.string "Tap" ), ( "at", Encode.float at ) ]

                Flip number ->
                    [ ( "tag", Encode.string "Flip" ), ( "number", Encode.int number ) ]

                Invert ->
                    [ ( "tag", Encode.string "Invert" ) ]

                Press pad { x, y, held } ->
                    [ ( "tag", Encode.string "Press" ), ( "pad", Encode.int pad ), ( "x", Encode.float x ), ( "y", Encode.float y ), ( "held", Encode.bool held ) ]

                Slide slider value ->
                    [ ( "tag", Encode.string "Slide" ), ( "slider", Encode.int slider ), ( "value", Encode.float value ) ]

                CameraOn ->
                    [ ( "tag", Encode.string "CameraOn" ) ]

                CameraOff ->
                    [ ( "tag", Encode.string "CameraOff" ) ]
            )
        )


decode : String -> Maybe Signal
decode =
    Decode.decodeString
        (Decode.field "tag" Decode.string
            |> Decode.andThen
                (\tag ->
                    case tag of
                        "Tap" ->
                            Decode.map Tap (Decode.field "at" Decode.float)

                        "Flip" ->
                            Decode.map Flip (Decode.field "number" Decode.int)

                        "Invert" ->
                            Decode.succeed Invert

                        "Press" ->
                            Decode.map2 Press
                                (Decode.field "pad" Decode.int)
                                (Decode.map3 (\x y held -> { x = x, y = y, held = held }) (Decode.field "x" Decode.float) (Decode.field "y" Decode.float) (Decode.field "held" Decode.bool))

                        "Slide" ->
                            Decode.map2 Slide (Decode.field "slider" Decode.int) (Decode.field "value" Decode.float)

                        "CameraOn" ->
                            Decode.succeed CameraOn

                        "CameraOff" ->
                            Decode.succeed CameraOff

                        _ ->
                            Decode.fail "not a signal"
                )
        )
        >> Result.toMaybe


echo : Echo -> String
echo { bpm, switches } =
    Encode.encode 0 (Encode.object [ ( "bpm", Encode.float bpm ), ( "switches", Encode.set Encode.int switches ) ])


heard : String -> Maybe Echo
heard =
    Decode.decodeString
        (Decode.map2 Echo
            (Decode.field "bpm" Decode.float)
            (Decode.field "switches" (Decode.map Set.fromList (Decode.list Decode.int)))
        )
        >> Result.toMaybe



-- MODEL


type alias Model =
    { link : Link
    , camera : Camera
    , echo : Echo
    , taps : Int
    , fingers : Dict Int Int
    , pads : Dict Int Touch
    , sliders : Dict Int Float
    }


type Link
    = Dialing { digits : String, error : Maybe String }
    | Joining
    | Linked Interop.Peer


type Camera
    = Resting
    | Starting
    | Rolling
    | Jammed String


init : Model
init =
    { link = Dialing { digits = "", error = Nothing }
    , camera = Resting
    , echo = { bpm = 128, switches = Set.empty }
    , taps = 0
    , fingers = Dict.empty
    , pads = Dict.empty
    , sliders = Dict.empty
    }



-- UPDATE


type Msg
    = KeyPressed Int
    | TapPressed Float
    | PadTouched { pointer : Int, x : Float, y : Float }
    | PadReleased Int
    | SliderMoved Int Float
    | CameraPressed
    | GotInterop Interop.ToElm


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        KeyPressed number ->
            case model.link of
                Dialing { digits } ->
                    let
                        code =
                            digits ++ String.fromInt number
                    in
                    if String.length code < 4 then
                        ( { model | link = Dialing { digits = code, error = Nothing } }, Cmd.none )

                    else
                        ( { model | link = Joining }, InteropPorts.fromElm (Interop.AcquireRemote { code = code, role = Interop.Guest }) )

                Joining ->
                    ( model, Cmd.none )

                Linked _ ->
                    ( model
                    , send model.link
                        (if number == 0 then
                            Invert

                         else
                            Flip number
                        )
                    )

        TapPressed at ->
            case model.link of
                Dialing _ ->
                    ( { model | link = Dialing { digits = "", error = Nothing } }, Cmd.none )

                Joining ->
                    ( model, Cmd.none )

                Linked _ ->
                    ( { model | taps = model.taps + 1 }, send model.link (Tap at) )

        PadTouched { pointer, x, y } ->
            let
                pad =
                    case Dict.get pointer model.fingers of
                        Just taken ->
                            Just taken

                        Nothing ->
                            List.head (List.filter (\number -> not (List.member number (Dict.values model.fingers))) (List.range 1 4))
            in
            case pad of
                Just number ->
                    let
                        touch =
                            { x = x, y = y, held = True }
                    in
                    ( { model | fingers = Dict.insert pointer number model.fingers, pads = Dict.insert number touch model.pads }
                    , send model.link (Press number touch)
                    )

                Nothing ->
                    ( model, Cmd.none )

        PadReleased pointer ->
            case Dict.get pointer model.fingers |> Maybe.andThen (\number -> Maybe.map (Tuple.pair number) (Dict.get number model.pads)) of
                Just ( number, touch ) ->
                    let
                        lifted =
                            { touch | held = False }
                    in
                    ( { model | fingers = Dict.remove pointer model.fingers, pads = Dict.insert number lifted model.pads }
                    , send model.link (Press number lifted)
                    )

                Nothing ->
                    ( model, Cmd.none )

        SliderMoved number value ->
            ( { model | sliders = Dict.insert number value model.sliders }, send model.link (Slide number value) )

        CameraPressed ->
            case ( model.link, model.camera ) of
                ( Linked _, Starting ) ->
                    ( model, Cmd.none )

                ( Linked peer, Rolling ) ->
                    ( { model | camera = Resting }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.ReleaseRemoteCam { peer = peer }), send model.link CameraOff ]
                    )

                ( Linked peer, _ ) ->
                    ( { model | camera = Starting }, InteropPorts.fromElm (Interop.AcquireRemoteCam { peer = peer }) )

                _ ->
                    ( model, Cmd.none )

        GotInterop Interop.AcquireRemoteCamOk ->
            case model.camera of
                Starting ->
                    ( { model | camera = Rolling }, send model.link CameraOn )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.AcquireRemoteCamErr { error }) ->
            case model.camera of
                Starting ->
                    ( { model | camera = Jammed error }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.AcquireRemoteOk { peer }) ->
            case model.link of
                Joining ->
                    ( { model | link = Linked peer }
                    , Cmd.batch (List.map (\( number, value ) -> send (Linked peer) (Slide number value)) (Dict.toList model.sliders))
                    )

                _ ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )

        GotInterop (Interop.AcquireRemoteErr { error }) ->
            case model.link of
                Joining ->
                    ( { model | link = Dialing { digits = "", error = Just error } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.RemoteReceived received) ->
            ( { model | echo = Maybe.withDefault model.echo (heard received.text) }, Cmd.none )

        GotInterop Interop.RemoteLost ->
            case model.link of
                Linked peer ->
                    ( { model | link = Dialing { digits = "", error = Just "The connection was lost." }, camera = Resting }
                    , InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer })
                    )

                _ ->
                    ( model, Cmd.none )

        GotInterop _ ->
            ( model, Cmd.none )


send : Link -> Signal -> Cmd Msg
send link signal =
    case link of
        Linked peer ->
            InteropPorts.fromElm (Interop.SendRemote { peer = peer, text = encode signal })

        _ ->
            Cmd.none



-- VIEW


view : Model -> Html Msg
view model =
    div
        [ class "dark fixed inset-0 grid touch-none gap-2.5 bg-[#0b0b0c] font-sans text-white select-none [-webkit-tap-highlight-color:transparent] [-webkit-touch-callout:none]"
        , class "pt-[max(0.75rem,env(safe-area-inset-top))] pr-[max(0.75rem,env(safe-area-inset-right))] pb-[max(0.75rem,env(safe-area-inset-bottom))] pl-[max(0.75rem,env(safe-area-inset-left))]"
        , class "grid-rows-[auto_minmax(0,1fr)_24dvh_auto_auto] [grid-template-areas:'head'_'pad'_'faders'_'keys'_'tap']"
        , class "landscape:grid-cols-[minmax(0,1fr)_22dvw_34dvw] landscape:grid-rows-[auto_auto_minmax(0,1fr)] landscape:[grid-template-areas:'pad_faders_head'_'pad_faders_keys'_'pad_faders_tap']"
        ]
        [ head model
        , surface model
        , div [ class "grid grid-cols-4 gap-2.5 [grid-area:faders]" ]
            (List.map (\number -> fader number (Maybe.withDefault 0 (Dict.get number model.sliders))) (List.range 1 4))
        , div [ class "grid grid-cols-5 gap-2 [grid-area:keys]" ]
            (List.map (key model) (List.range 1 9 ++ [ 0 ]))
        , tapper model
        ]


legend : String
legend =
    "text-[9px] font-medium tracking-[0.22em] text-white/35 uppercase"


head : Model -> Html Msg
head model =
    div [ class "flex h-10 items-center gap-2 pl-1 [grid-area:head]" ]
        [ div [ class "flex min-w-0 flex-1 items-center gap-2" ]
            [ span
                [ class "size-1.5 rounded-full"
                , class
                    (case model.link of
                        Linked _ ->
                            "bg-[#ff9e64] shadow-[0_0_8px_#ff9e64]"

                        Joining ->
                            "animate-pulse bg-[#ff9e64]"

                        Dialing _ ->
                            "bg-white/15"
                    )
                ]
                []
            , span [ class "truncate text-[11px] font-semibold tracking-[0.22em] text-white/80 uppercase" ] [ text "Subtract" ]
            , span [ class legend, class "landscape:hidden" ] [ text "Remote" ]
            ]
        , lens model
        , div
            [ class "flex h-9 min-w-24 items-center justify-end gap-2 rounded-md border border-white/10 bg-black px-3 font-mono shadow-[inset_0_1px_6px_rgb(0_0_0/0.9)]"
            , attribute "role" "status"
            ]
            (case model.link of
                Dialing { digits } ->
                    [ span [ class legend ] [ text "Code" ]
                    , span [ class "text-lg tracking-[0.2em] text-[#ff9e64] tabular-nums" ] [ text (String.padRight 4 '·' digits) ]
                    ]

                Joining ->
                    [ span [ class "animate-pulse text-xs tracking-[0.22em] text-[#ff9e64] uppercase" ] [ text "Linking" ] ]

                Linked _ ->
                    [ Html.Keyed.node "span"
                        [ class "flex" ]
                        [ ( String.fromFloat model.echo.bpm ++ " " ++ String.fromInt model.taps
                          , span [ class "size-1.5 animate-beat rounded-full bg-[#ff9e64]", style "animation-duration" (String.fromFloat (60 / model.echo.bpm) ++ "s") ] []
                          )
                        ]
                    , span [ class "text-lg text-white tabular-nums" ] [ text (String.padLeft 3 '0' (String.fromInt (round model.echo.bpm))) ]
                    , span [ class legend ] [ text "Bpm" ]
                    ]
            )
        ]


lens : Model -> Html Msg
lens model =
    let
        label =
            case model.camera of
                Rolling ->
                    "Stop the camera"

                _ ->
                    "Start the camera"
    in
    button
        [ type_ "button"
        , class "flex size-9 shrink-0 items-center justify-center rounded-md border outline-none transition-[background-color,box-shadow,color] duration-150 disabled:opacity-40"
        , class
            (case model.camera of
                Rolling ->
                    "border-[#ffbd96] bg-[#ff9e64] text-black shadow-[0_0_18px_rgb(255_158_100/0.45),inset_0_1px_0_rgb(255_255_255/0.45)]"

                Starting ->
                    "animate-pulse border-black bg-linear-to-b from-[#29292b] to-[#1b1b1c] text-[#ff9e64]"

                _ ->
                    "border-black bg-linear-to-b from-[#29292b] to-[#1b1b1c] text-white/55 shadow-[inset_0_1px_0_rgb(255_255_255/0.08),0_2px_4px_rgb(0_0_0/0.6)]"
            )
        , attribute "aria-label" label
        , disabled
            (case model.link of
                Linked _ ->
                    False

                _ ->
                    True
            )
        , on "pointerdown" (Decode.succeed CameraPressed)
        ]
        [ Phosphor.videoCamera Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml [] ]


surface : Model -> Html Msg
surface model =
    div
        [ class "relative overflow-hidden rounded-xl border border-black bg-[#101011] shadow-[inset_0_2px_14px_rgb(0_0_0/0.9),0_1px_0_rgb(255_255_255/0.06)] [grid-area:pad] [&_*]:pointer-events-none"
        , style "background-image" "radial-gradient(rgb(255 255 255 / 0.08) 1px, transparent 1px)"
        , style "background-size" "22px 22px"
        , style "background-position" "center"
        , attribute "aria-label" "X/Y pad"
        , on "pointerdown" touched
        , on "pointermove" touched
        , on "pointerup" (Decode.map PadReleased (Decode.field "pointerId" Decode.int))
        , on "pointercancel" (Decode.map PadReleased (Decode.field "pointerId" Decode.int))
        ]
        (span [ class legend, class "absolute top-2.5 left-3" ] [ text "X / Y" ]
            :: (case model.link of
                    Dialing { error } ->
                        div [ class "absolute inset-0 flex flex-col items-center justify-center gap-2 px-8 text-center" ]
                            [ p [ class "text-[11px] leading-relaxed font-medium tracking-[0.22em] text-white/50 uppercase" ] [ text "Enter the code shown on your computer" ]
                            , p [ class "text-xs text-[#ff9e64]/80" ] [ text (Maybe.withDefault "" error) ]
                            ]

                    Joining ->
                        text ""

                    Linked _ ->
                        case model.camera of
                            Jammed error ->
                                p [ class "absolute inset-x-0 bottom-3 px-6 text-center text-xs text-[#ff9e64]/80" ] [ text ("Camera: " ++ error) ]

                            _ ->
                                text ""
               )
            :: List.concatMap finger (Dict.toList model.pads)
        )


finger : ( Int, Touch ) -> List (Html msg)
finger ( number, { x, y, held } ) =
    let
        left =
            style "left" (percent x)

        top =
            style "top" (percent (1 - y))
    in
    [ div [ class "absolute inset-y-0 w-px bg-[#ff9e64]/25", classList [ ( "hidden", not held ) ], left ] []
    , div [ class "absolute inset-x-0 h-px bg-[#ff9e64]/25", classList [ ( "hidden", not held ) ], top ] []
    , div
        [ class "absolute flex size-14 -translate-1/2 items-center justify-center rounded-full border font-mono text-xs transition-[opacity,box-shadow] duration-300"
        , class
            (if held then
                "border-[#ff9e64] bg-[#ff9e64]/15 text-[#ff9e64] shadow-[0_0_28px_rgb(255_158_100/0.45)]"

             else
                "border-white/20 text-white/30"
            )
        , left
        , top
        ]
        [ text (String.fromInt number) ]
    ]


fader : Int -> Float -> Html Msg
fader number value =
    div
        [ class "relative rounded-lg border border-white/5 bg-[#151516] shadow-[inset_0_1px_0_rgb(255_255_255/0.04)] [&_*]:pointer-events-none"
        , attribute "role" "slider"
        , attribute "aria-label" ("Slider " ++ String.fromInt number)
        , attribute "aria-valuemin" "0"
        , attribute "aria-valuemax" "100"
        , attribute "aria-valuenow" (String.fromInt (round (value * 100)))
        , on "pointerdown" (slid number)
        , on "pointermove" (slid number)
        ]
        [ span [ class legend, class "absolute top-1.5 left-2" ] [ text (String.fromInt number) ]
        , div [ class "absolute inset-y-5 left-1/2 w-1 -translate-x-1/2 overflow-hidden rounded-full bg-black shadow-[0_1px_0_rgb(255_255_255/0.07)]" ]
            [ div [ class "absolute inset-x-0 bottom-0 bg-[#ff9e64]", style "height" (percent value) ] [] ]
        , div
            [ class "absolute left-1/2 flex h-10 w-3/5 max-w-16 -translate-x-1/2 items-center rounded-md border border-black bg-linear-to-b from-[#3b3b3d] to-[#222223] shadow-[inset_0_1px_0_rgb(255_255_255/0.14),0_6px_10px_rgb(0_0_0/0.6)]"
            , style "bottom" ("calc((100% - 2.5rem) * " ++ String.fromFloat value ++ ")")
            ]
            [ span [ class "h-px w-full bg-white/80" ] [] ]
        ]


key : Model -> Int -> Html Msg
key model number =
    let
        lit =
            Set.member number model.echo.switches
    in
    button
        [ type_ "button"
        , class "relative flex h-[7dvh] min-h-11 items-center justify-center rounded-lg border font-mono text-lg outline-none transition-[background-color,box-shadow,color] duration-150 active:brightness-150 landscape:h-[15dvh]"
        , class
            (if lit then
                "border-[#ffbd96] bg-[#ff9e64] text-black shadow-[0_0_22px_rgb(255_158_100/0.45),inset_0_1px_0_rgb(255_255_255/0.45)]"

             else
                "border-black bg-linear-to-b from-[#29292b] to-[#1b1b1c] text-white/55 shadow-[inset_0_1px_0_rgb(255_255_255/0.08),0_2px_4px_rgb(0_0_0/0.6)]"
            )
        , attribute "aria-label"
            (case ( model.link, number ) of
                ( Linked _, 0 ) ->
                    "Invert the switches"

                ( Linked _, _ ) ->
                    "Switch "
                        ++ String.fromInt number
                        ++ (if lit then
                                " on"

                            else
                                " off"
                           )

                _ ->
                    "Digit " ++ String.fromInt number
            )
        , on "pointerdown" (Decode.succeed (KeyPressed number))
        ]
        [ text (String.fromInt number)
        , if number == 0 then
            span [ class "absolute bottom-1 font-sans text-[7px] font-medium tracking-[0.2em] uppercase opacity-60" ] [ text "Inv" ]

          else
            text ""
        ]


tapper : Model -> Html Msg
tapper model =
    let
        label =
            case model.link of
                Linked _ ->
                    "Tap"

                _ ->
                    "Clear"
    in
    button
        [ type_ "button"
        , class "flex h-[9dvh] min-h-14 items-center justify-center rounded-lg border border-black bg-linear-to-b from-[#29292b] to-[#1b1b1c] text-sm font-semibold tracking-[0.3em] text-white/70 uppercase shadow-[inset_0_1px_0_rgb(255_255_255/0.08),0_2px_4px_rgb(0_0_0/0.6)] outline-none [grid-area:tap] active:bg-none active:bg-[#ff9e64] active:text-black landscape:h-auto"
        , attribute "aria-label" label
        , on "pointerdown" (Decode.map TapPressed (Decode.field "timeStamp" Decode.float))
        ]
        [ text label ]


percent : Float -> String
percent value =
    String.fromFloat (value * 100) ++ "%"


touched : Decode.Decoder Msg
touched =
    pressed
        (Decode.map5 (\pointer x y width height -> PadTouched { pointer = pointer, x = clamp 0 1 (x / width), y = clamp 0 1 (1 - y / height) })
            (Decode.field "pointerId" Decode.int)
            (Decode.field "offsetX" Decode.float)
            (Decode.field "offsetY" Decode.float)
            (Decode.at [ "currentTarget", "clientWidth" ] Decode.float)
            (Decode.at [ "currentTarget", "clientHeight" ] Decode.float)
        )


slid : Int -> Decode.Decoder Msg
slid number =
    pressed
        (Decode.map2 (\y height -> SliderMoved number (clamp 0 1 (1 - (y - 20) / (height - 40))))
            (Decode.field "offsetY" Decode.float)
            (Decode.at [ "currentTarget", "clientHeight" ] Decode.float)
        )


pressed : Decode.Decoder msg -> Decode.Decoder msg
pressed decoder =
    Decode.field "buttons" Decode.int
        |> Decode.andThen
            (\buttons ->
                if buttons == 0 then
                    Decode.fail "hovering"

                else
                    decoder
            )
