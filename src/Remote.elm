module Remote exposing (Echo, Link, Model, Msg(..), Signal(..), Touch, Used, decode, echo, encode, init, update, view)

import Browser.Events
import Browser.Navigation as Navigation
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
import Process
import Set exposing (Set)
import Task



-- WIRE


type Signal
    = Tap Float
    | Flip Int
    | Press Int Touch
    | Slide Int Float
    | CameraOn
    | CameraOff


type alias Touch =
    { x : Float, y : Float, held : Bool }


type alias Echo =
    { bpm : Float, switches : Set Int, used : Used }


type alias Used =
    { switches : Set Int, sliders : Set Int, pads : Set Int }


encode : Signal -> String
encode signal =
    Encode.encode 0
        (Encode.object
            (case signal of
                Tap at ->
                    [ ( "tag", Encode.string "Tap" ), ( "at", Encode.float at ) ]

                Flip number ->
                    [ ( "tag", Encode.string "Flip" ), ( "number", Encode.int number ) ]

                Press number { x, y, held } ->
                    [ ( "tag", Encode.string "Press" ), ( "finger", Encode.int number ), ( "x", Encode.float x ), ( "y", Encode.float y ), ( "held", Encode.bool held ) ]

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

                        "Press" ->
                            Decode.map2 Press
                                (Decode.field "finger" Decode.int)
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
echo { bpm, switches, used } =
    Encode.encode 0
        (Encode.object
            [ ( "bpm", Encode.float bpm )
            , ( "switches", Encode.set Encode.int switches )
            , ( "used"
              , Encode.object
                    [ ( "switches", Encode.set Encode.int used.switches )
                    , ( "sliders", Encode.set Encode.int used.sliders )
                    , ( "pads", Encode.set Encode.int used.pads )
                    ]
              )
            ]
        )


heard : String -> Maybe Echo
heard =
    let
        numbers =
            Decode.map Set.fromList (Decode.list Decode.int)
    in
    Decode.decodeString
        (Decode.map3 Echo
            (Decode.field "bpm" Decode.float)
            (Decode.field "switches" numbers)
            (Decode.field "used"
                (Decode.map3 Used
                    (Decode.field "switches" numbers)
                    (Decode.field "sliders" numbers)
                    (Decode.field "pads" numbers)
                )
            )
        )
        >> Result.toMaybe



-- MODEL


type alias Model =
    { link : Link
    , echo : Echo
    , taps : Int
    , fingers : Dict Int Int
    , pads : Dict Int Touch
    , sliders : Dict Int Float
    }


type Link
    = Dialing String
    | Joining { code : String, retries : Int, resume : Resume }
    | Parked { code : String, error : String }
    | Linked Interop.Peer Camera


type Resume
    = Rest
    | Film


type Camera
    = Resting
    | Starting
    | Rolling
    | Jammed String


init : Maybe String -> ( Model, Cmd Msg )
init opened =
    let
        ( link, cmd ) =
            case opened of
                Just code ->
                    join Rest code

                Nothing ->
                    ( Dialing "", Cmd.none )
    in
    ( { link = link
      , echo = { bpm = 128, switches = Set.empty, used = { switches = Set.empty, sliders = Set.empty, pads = Set.empty } }
      , taps = 0
      , fingers = Dict.empty
      , pads = Dict.empty
      , sliders = Dict.empty
      }
    , cmd
    )


join : Resume -> String -> ( Link, Cmd Msg )
join resume code =
    ( Joining { code = code, retries = 120, resume = resume }, InteropPorts.fromElm (Interop.AcquireRemote { code = code, role = Interop.Guest }) )



-- UPDATE


type Msg
    = DigitPressed Int
    | SwitchPressed Int
    | TapPressed Float
    | ClearPressed
    | PadTouched Int { x : Float, y : Float }
    | PadReleased Int
    | SliderMoved Int Float
    | CameraPressed
    | RetryPressed
    | VisibilityChanged Browser.Events.Visibility
    | Redialed String
    | GotInterop Interop.RemoteEvent


update : Maybe Navigation.Key -> Msg -> Model -> ( Model, Cmd Msg )
update navigation msg model =
    case msg of
        DigitPressed number ->
            case model.link of
                Dialing digits ->
                    let
                        code =
                            digits ++ String.fromInt number
                    in
                    if String.length code < 4 then
                        ( { model | link = Dialing code }, Cmd.none )

                    else
                        Tuple.mapBoth (\link -> { model | link = link })
                            (\cmd -> Cmd.batch [ cmd, visit navigation ("/r/" ++ code) ])
                            (join Rest code)

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

                Linked _ _ ->
                    ( model, Cmd.none )

        SwitchPressed number ->
            if Set.member number model.echo.used.switches then
                ( model, send model.link (Flip number) )

            else
                ( model, Cmd.none )

        TapPressed at ->
            case model.link of
                Linked _ _ ->
                    ( { model | taps = model.taps + 1 }, send model.link (Tap at) )

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

        ClearPressed ->
            case model.link of
                Dialing _ ->
                    ( { model | link = Dialing "" }, Cmd.none )

                Joining _ ->
                    ( { model | link = Dialing "" }, visit navigation "/r" )

                Parked _ ->
                    ( { model | link = Dialing "" }, visit navigation "/r" )

                Linked _ _ ->
                    ( model, Cmd.none )

        PadTouched pointer { x, y } ->
            let
                busy =
                    Dict.values model.fingers
            in
            case
                Dict.get pointer model.fingers
                    |> Maybe.map List.singleton
                    |> Maybe.withDefault (List.filter (\number -> not (List.member number busy)) (Set.toList model.echo.used.pads))
            of
                number :: _ ->
                    let
                        touch =
                            { x = x, y = y, held = True }
                    in
                    ( { model | fingers = Dict.insert pointer number model.fingers, pads = Dict.insert number touch model.pads }
                    , send model.link (Press number touch)
                    )

                [] ->
                    ( model, Cmd.none )

        PadReleased pointer ->
            case Maybe.andThen (\number -> Maybe.map (Tuple.pair number) (Dict.get number model.pads)) (Dict.get pointer model.fingers) of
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
            if Set.member number model.echo.used.sliders then
                ( { model | sliders = Dict.insert number value model.sliders }, send model.link (Slide number value) )

            else
                ( model, Cmd.none )

        CameraPressed ->
            case model.link of
                Linked peer camera ->
                    case camera of
                        Starting ->
                            ( model, Cmd.none )

                        Rolling ->
                            ( { model | link = Linked peer Resting }
                            , Cmd.batch [ InteropPorts.fromElm (Interop.ReleaseRemoteCam { peer = peer }), send model.link CameraOff ]
                            )

                        Resting ->
                            ( { model | link = Linked peer Starting }, InteropPorts.fromElm (Interop.AcquireRemoteCam { peer = peer }) )

                        Jammed _ ->
                            ( { model | link = Linked peer Starting }, InteropPorts.fromElm (Interop.AcquireRemoteCam { peer = peer }) )

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

        GotInterop Interop.AcquireRemoteCamOk ->
            case model.link of
                Linked peer camera ->
                    case camera of
                        Starting ->
                            ( { model | link = Linked peer Rolling }, send model.link CameraOn )

                        Resting ->
                            ( model, Cmd.none )

                        Rolling ->
                            ( model, Cmd.none )

                        Jammed _ ->
                            ( model, Cmd.none )

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.AcquireRemoteCamErr { error }) ->
            case model.link of
                Linked peer camera ->
                    case camera of
                        Starting ->
                            ( { model | link = Linked peer (Jammed error) }, Cmd.none )

                        Resting ->
                            ( model, Cmd.none )

                        Rolling ->
                            ( model, Cmd.none )

                        Jammed _ ->
                            ( model, Cmd.none )

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

        RetryPressed ->
            case model.link of
                Parked { code } ->
                    Tuple.mapFirst (\link -> { model | link = link }) (join Rest code)

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Linked _ _ ->
                    ( model, Cmd.none )

        VisibilityChanged Browser.Events.Visible ->
            case model.link of
                Parked { code } ->
                    Tuple.mapFirst (\link -> { model | link = link }) (join Rest code)

                Joining joining ->
                    ( { model | link = Joining { joining | retries = 120 } }, Cmd.none )

                Dialing _ ->
                    ( model, Cmd.none )

                Linked _ _ ->
                    ( model, Cmd.none )

        VisibilityChanged Browser.Events.Hidden ->
            ( model, Cmd.none )

        Redialed code ->
            case model.link of
                Joining joining ->
                    if joining.code == code then
                        ( model, InteropPorts.fromElm (Interop.AcquireRemote { code = code, role = Interop.Guest }) )

                    else
                        ( model, Cmd.none )

                Dialing _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

                Linked _ _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.AcquireRemoteOk { code, peer }) ->
            let
                spare =
                    ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )
            in
            case model.link of
                Joining joining ->
                    if joining.code /= code then
                        spare

                    else
                        let
                            ( camera, filming ) =
                                case joining.resume of
                                    Film ->
                                        ( Starting, [ InteropPorts.fromElm (Interop.AcquireRemoteCam { peer = peer }) ] )

                                    Rest ->
                                        ( Resting, [] )

                            link =
                                Linked peer camera
                        in
                        ( { model | link = link }
                        , Cmd.batch (filming ++ List.map (\( number, value ) -> send link (Slide number value)) (Dict.toList model.sliders))
                        )

                Dialing _ ->
                    spare

                Parked _ ->
                    spare

                Linked _ _ ->
                    spare

        GotInterop (Interop.AcquireRemoteErr { code, error }) ->
            case model.link of
                Joining joining ->
                    if joining.code /= code then
                        ( model, Cmd.none )

                    else if joining.retries > 0 then
                        ( { model | link = Joining { joining | retries = joining.retries - 1 } }
                        , Task.perform (\_ -> Redialed code) (Process.sleep 1000)
                        )

                    else
                        ( { model | link = Parked { code = code, error = error } }, Cmd.none )

                Dialing _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )

                Linked _ _ ->
                    ( model, Cmd.none )

        GotInterop (Interop.RemoteReceived received) ->
            ( { model | echo = Maybe.withDefault model.echo (heard received.text) }, Cmd.none )

        GotInterop (Interop.RemoteLost { code }) ->
            case model.link of
                Linked peer camera ->
                    let
                        ( link, cmd ) =
                            join
                                (case camera of
                                    Rolling ->
                                        Film

                                    Resting ->
                                        Rest

                                    Starting ->
                                        Rest

                                    Jammed _ ->
                                        Rest
                                )
                                code
                    in
                    ( { model
                        | link = link
                        , fingers = Dict.empty
                        , pads = Dict.map (\_ touch -> { touch | held = False }) model.pads
                      }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }), cmd ]
                    )

                Dialing _ ->
                    ( model, Cmd.none )

                Joining _ ->
                    ( model, Cmd.none )

                Parked _ ->
                    ( model, Cmd.none )


visit : Maybe Navigation.Key -> String -> Cmd msg
visit navigation path =
    Maybe.withDefault Cmd.none (Maybe.map (\held -> Navigation.replaceUrl held path) navigation)


send : Link -> Signal -> Cmd Msg
send link signal =
    case link of
        Linked peer _ ->
            InteropPorts.fromElm (Interop.SendRemote { peer = peer, text = encode signal })

        Dialing _ ->
            Cmd.none

        Joining _ ->
            Cmd.none

        Parked _ ->
            Cmd.none



-- VIEW


view : Model -> Html Msg
view model =
    div
        [ class "dark fixed inset-0 flex touch-none flex-col gap-2.5 bg-black font-sans text-white select-none [-webkit-tap-highlight-color:transparent] [-webkit-touch-callout:none]"
        , class "pt-[max(0.75rem,env(safe-area-inset-top))] pr-[max(0.75rem,env(safe-area-inset-right))] pb-[max(0.75rem,env(safe-area-inset-bottom))] pl-[max(0.75rem,env(safe-area-inset-left))]"
        ]
        (case model.link of
            Dialing digits ->
                [ panel
                    [ p [ class "text-[11px] leading-relaxed font-medium tracking-[0.08em] text-white/70 uppercase" ] [ text "Enter the code shown on your computer" ]
                    , p [ class "font-mono text-4xl tracking-[0.3em] text-[#6effd6] tabular-nums" ] [ text (String.padRight 4 '·' digits) ]
                    ]
                , keypad { off = False }
                , bar Nothing clear
                ]

            Joining { code } ->
                [ panel
                    [ p [ class "text-[11px] leading-relaxed font-medium tracking-[0.08em] text-white/70 uppercase" ] [ text "Linking" ]
                    , p [ class "animate-pulse font-mono text-4xl tracking-[0.3em] text-[#6effd6] tabular-nums" ] [ text code ]
                    , p [ class "text-xs text-white/50" ] [ text ("Open /" ++ code ++ " on your computer") ]
                    ]
                ]

            Parked { code, error } ->
                [ panel
                    [ p [ class "text-xs text-[#f7e300]" ] [ text error ]
                    , button
                        [ type_ "button"
                        , class tile
                        , class (plate False)
                        , class "px-4 text-[11px] tracking-[0.04em] uppercase"
                        , attribute "aria-label" ("Try " ++ code ++ " again")
                        , on "pointerdown" (Decode.succeed RetryPressed)
                        ]
                        [ text "Try again" ]
                    ]
                , keypad { off = True }
                , bar Nothing clear
                ]

            Linked _ camera ->
                [ div [ class "grid min-h-0 flex-1 gap-2.5 portrait:grid-rows-[2fr_3fr] landscape:grid-cols-5" ]
                    [ div [ class "grid min-h-0 grid-cols-5 grid-rows-[1fr_auto] landscape:col-span-2 gap-1.5 landscape:gap-2.5" ]
                        (List.map (\number -> fader (Set.member number model.echo.used.sliders) number (Maybe.withDefault 0 (Dict.get number model.sliders))) (List.range 0 4)
                            ++ List.map (switch model.echo) (List.range 0 4)
                        )
                    , surface model
                    ]
                , case camera of
                    Jammed error ->
                        p [ class "truncate text-center text-xs text-[#f7e300]" ] [ text ("Camera: " ++ error) ]

                    Resting ->
                        text ""

                    Starting ->
                        text ""

                    Rolling ->
                        text ""
                , bar (Just camera) (tapper model)
                ]
        )


legend : String
legend =
    "text-[9px] font-medium tracking-[0.08em] text-white/70 uppercase"


well : String
well =
    "rounded-xs border border-[#262626] bg-[#0d0d0d]"


plate : Bool -> String
plate lit =
    if lit then
        "border-[#f7e300] border-b-4 border-b-[#a89b00] bg-[#f7e300] text-black"

    else
        "border-[#2e2e2e] bg-[#161616] text-white/85"


panel : List (Html Msg) -> Html Msg
panel =
    div [ class well, class "flex min-h-0 flex-1 flex-col items-center justify-center gap-3 px-8 text-center", attribute "role" "status" ]


bar : Maybe Camera -> Html Msg -> Html Msg
bar camera action =
    div [ class "flex h-14 items-stretch gap-2.5 border-t border-white/15 pt-2.5" ]
        [ lens camera
        , div [ class "flex-1" ] []
        , action
        ]


lens : Maybe Camera -> Html Msg
lens camera =
    button
        [ type_ "button"
        , class "flex w-11 shrink-0 items-center justify-center rounded-xs border outline-none transition-[background-color,box-shadow,color] duration-150 disabled:opacity-40"
        , class (plate (camera == Just Rolling))
        , classList [ ( "animate-pulse", camera == Just Starting ) ]
        , attribute "aria-label"
            (case camera of
                Just Rolling ->
                    "Stop the camera"

                Just Resting ->
                    "Start the camera"

                Just Starting ->
                    "Start the camera"

                Just (Jammed _) ->
                    "Start the camera"

                Nothing ->
                    "Start the camera"
            )
        , disabled (camera == Nothing)
        , on "pointerdown" (Decode.succeed CameraPressed)
        ]
        [ Phosphor.videoCamera Phosphor.Regular |> Phosphor.withClass "size-5" |> Phosphor.toHtml [] ]


surface : Model -> Html Msg
surface model =
    div
        [ class well
        , class "relative min-h-0 overflow-hidden landscape:col-span-3 transition-opacity duration-200 [&_*]:pointer-events-none"
        , classList [ ( "opacity-30", Set.isEmpty model.echo.used.pads ) ]
        , attribute "aria-disabled" (flag (Set.isEmpty model.echo.used.pads))
        , style "background-image" "radial-gradient(rgb(255 255 255 / 0.1) 1px, transparent 1px)"
        , style "background-size" "22px 22px"
        , style "background-position" "center"
        , attribute "aria-label" "Pad"
        , on "pointerdown" touched
        , on "pointermove" touched
        , on "pointerup" released
        , on "pointercancel" released
        ]
        (span [ class legend, class "absolute inset-x-0 top-2.5 text-center" ] [ text "Pad" ]
            :: List.concatMap
                (\number ->
                    let
                        { x, y, held } =
                            Maybe.withDefault { x = 0.5, y = 0.5, held = False } (Dict.get number model.pads)

                        left =
                            style "left" (percent x)

                        top =
                            style "top" (percent (1 - y))

                        ink =
                            if number == 0 then
                                { line = "bg-[#6effd6]/30", mark = "text-[#6effd6]" }

                            else
                                { line = "bg-[#f7e300]/30", mark = "text-[#f7e300]" }
                    in
                    [ div [ class "absolute inset-y-0 w-px", class ink.line, classList [ ( "hidden", not held ) ], left ] []
                    , div [ class "absolute inset-x-0 h-px", class ink.line, classList [ ( "hidden", not held ) ], top ] []
                    , div
                        [ class "absolute flex size-12 -translate-1/2 items-center justify-center transition-[opacity,filter] duration-300"
                        , class ink.mark
                        , class
                            (if held then
                                "opacity-100"

                             else
                                "opacity-70"
                            )
                        , left
                        , top
                        ]
                        [ Phosphor.crosshairSimple Phosphor.Regular |> Phosphor.withClass "absolute inset-0 size-full" |> Phosphor.toHtml []
                        , span [ class "text-xs font-semibold tabular-nums" ] [ text (String.fromInt number) ]
                        ]
                    ]
                )
                (Set.toList model.echo.used.pads)
        )


tile : String
tile =
    "flex h-11 items-center justify-center rounded-xs border text-sm font-medium outline-none transition-[background-color,border-color,color,opacity] duration-150 active:brightness-125 disabled:opacity-30"


fader : Bool -> Int -> Float -> Html Msg
fader used number value =
    div
        [ class well
        , class "relative overflow-hidden transition-opacity duration-200 [&_*]:pointer-events-none"
        , classList [ ( "opacity-30", not used ) ]
        , attribute "aria-disabled" (flag (not used))
        , attribute "role" "slider"
        , attribute "aria-label" ("Slider " ++ String.fromInt number)
        , attribute "aria-valuemin" "0"
        , attribute "aria-valuemax" "100"
        , attribute "aria-valuenow" (String.fromInt (round (value * 100)))
        , on "pointerdown" (slid number)
        , on "pointermove" (slid number)
        ]
        [ div [ class "absolute inset-x-0 bottom-0 bg-[#6effd6]", style "height" (percent value) ] [] ]


keypad : { off : Bool } -> Html Msg
keypad { off } =
    div [ class "grid grid-cols-10 gap-1.5 landscape:gap-2.5" ]
        (List.map (\number -> key { label = "Digit " ++ String.fromInt number, lit = False, off = off, msg = DigitPressed number } number) (List.range 0 9))


switch : Echo -> Int -> Html Msg
switch { switches, used } number =
    let
        lit =
            Set.member number switches
    in
    key
        { label =
            "Switch "
                ++ String.fromInt number
                ++ (if lit then
                        " on"

                    else
                        " off"
                   )
        , lit = lit
        , off = not (Set.member number used.switches)
        , msg = SwitchPressed number
        }
        number


key : { label : String, lit : Bool, off : Bool, msg : Msg } -> Int -> Html Msg
key { label, lit, off, msg } number =
    button
        [ type_ "button"
        , class tile
        , class (plate lit)
        , attribute "aria-label" label
        , disabled off
        , on "pointerdown" (Decode.succeed msg)
        ]
        [ text (String.fromInt number) ]


tapper : Model -> Html Msg
tapper model =
    button
        [ type_ "button"
        , class "flex shrink-0 items-center gap-2 rounded-xs border px-3.5 outline-none active:brightness-110"
        , class (plate True)
        , attribute "aria-label" "Tap"
        , on "pointerdown" (Decode.map TapPressed (Decode.field "timeStamp" Decode.float))
        ]
        [ Phosphor.handTap Phosphor.Bold |> Phosphor.withClass "size-5" |> Phosphor.toHtml []
        , span [ class "text-base font-semibold tabular-nums" ] [ text (String.padLeft 3 '0' (String.fromInt (round model.echo.bpm))) ]
        , span [ class "text-[9px] font-semibold tracking-[0.08em] text-black/70 uppercase" ] [ text "Bpm" ]
        , Html.Keyed.node "span"
            [ class "flex" ]
            [ ( String.fromFloat model.echo.bpm ++ " " ++ String.fromInt model.taps
              , span [ class "size-1.5 animate-beat rounded-full bg-black", style "animation-duration" (String.fromFloat (60 / model.echo.bpm) ++ "s") ] []
              )
            ]
        ]


clear : Html Msg
clear =
    button
        [ type_ "button"
        , class "flex shrink-0 items-center rounded-xs border px-4 text-[11px] font-medium tracking-[0.04em] uppercase outline-none active:brightness-125"
        , class (plate False)
        , attribute "aria-label" "Clear"
        , on "pointerdown" (Decode.succeed ClearPressed)
        ]
        [ text "Clear" ]


flag : Bool -> String
flag on =
    if on then
        "true"

    else
        "false"


percent : Float -> String
percent value =
    String.fromFloat (value * 100) ++ "%"


touched : Decode.Decoder Msg
touched =
    pressed
        (Decode.map5 (\pointer x y width height -> PadTouched pointer { x = clamp 0 1 (x / width), y = clamp 0 1 (1 - y / height) })
            (Decode.field "pointerId" Decode.int)
            (Decode.field "offsetX" Decode.float)
            (Decode.field "offsetY" Decode.float)
            (Decode.at [ "currentTarget", "clientWidth" ] Decode.float)
            (Decode.at [ "currentTarget", "clientHeight" ] Decode.float)
        )


released : Decode.Decoder Msg
released =
    Decode.map PadReleased (Decode.field "pointerId" Decode.int)


slid : Int -> Decode.Decoder Msg
slid number =
    pressed
        (Decode.map2 (\y height -> SliderMoved number (clamp 0 1 (1 - y / height)))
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
