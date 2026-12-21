module Remote exposing (Camera, Deck(..), Echo, Link, Model, Msg(..), Signal(..), Touch, Used, decode, echo, encode, init, update, view)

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
    | Press Int Int Touch
    | Slide Int Float
    | CameraOn
    | CameraOff


type alias Touch =
    { x : Float, y : Float, held : Bool }


type alias Echo =
    { bpm : Float, switches : Set Int, used : Used }


type alias Used =
    { switches : Set Int, sliders : Set Int, pads : Set ( Int, Int ) }


encode : Signal -> String
encode signal =
    Encode.encode 0
        (Encode.object
            (case signal of
                Tap at ->
                    [ ( "tag", Encode.string "Tap" ), ( "at", Encode.float at ) ]

                Flip number ->
                    [ ( "tag", Encode.string "Flip" ), ( "number", Encode.int number ) ]

                Press pad number { x, y, held } ->
                    [ ( "tag", Encode.string "Press" ), ( "pad", Encode.int pad ), ( "bank", Encode.int number ), ( "x", Encode.float x ), ( "y", Encode.float y ), ( "held", Encode.bool held ) ]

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
                            Decode.map3 Press
                                (Decode.field "pad" Decode.int)
                                (Decode.field "bank" Decode.int)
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
                    , ( "pads", Encode.set (\( pad, number ) -> Encode.object [ ( "pad", Encode.int pad ), ( "bank", Encode.int number ) ]) used.pads )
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
                    (Decode.field "pads" (Decode.map Set.fromList (Decode.list (Decode.map2 Tuple.pair (Decode.field "pad" Decode.int) (Decode.field "bank" Decode.int)))))
                )
            )
        )
        >> Result.toMaybe



-- MODEL


type alias Model =
    { link : Link
    , camera : Camera
    , echo : Echo
    , taps : Int
    , deck : Deck
    , banks : Dict Int Int
    , pads : Dict ( Int, Int ) Touch
    , sliders : Dict Int Float
    }


type Link
    = Dialing { digits : String, error : Maybe String }
    | Joining
    | Linked Interop.Peer


type Deck
    = Sliders
    | Pads


type Camera
    = Resting
    | Starting
    | Rolling
    | Jammed String


init : Model
init =
    { link = Dialing { digits = "", error = Nothing }
    , camera = Resting
    , echo = { bpm = 128, switches = Set.empty, used = { switches = Set.empty, sliders = Set.empty, pads = Set.empty } }
    , taps = 0
    , deck = Sliders
    , banks = Dict.empty
    , pads = Dict.empty
    , sliders = Dict.empty
    }



-- UPDATE


type Msg
    = KeyPressed Int
    | TapPressed Float
    | DeckPressed Deck
    | BankPressed Int Int
    | PadTouched Int { x : Float, y : Float }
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
                    if Set.member number model.echo.used.switches then
                        ( model, send model.link (Flip number) )

                    else
                        ( model, Cmd.none )

        TapPressed at ->
            case model.link of
                Dialing _ ->
                    ( { model | link = Dialing { digits = "", error = Nothing } }, Cmd.none )

                Joining ->
                    ( model, Cmd.none )

                Linked _ ->
                    ( { model | taps = model.taps + 1 }, send model.link (Tap at) )

        DeckPressed shown ->
            ( { model | deck = shown }, Cmd.none )

        BankPressed pad number ->
            let
                old =
                    bank pad model
            in
            case ( Set.member ( pad, number ) model.echo.used.pads, Maybe.map (\touch -> ( touch.held, { touch | held = False } )) (Dict.get ( pad, old ) model.pads) ) of
                ( False, _ ) ->
                    ( model, Cmd.none )

                ( True, Just ( True, lifted ) ) ->
                    ( { model | banks = Dict.insert pad number model.banks, pads = Dict.insert ( pad, old ) lifted model.pads }
                    , send model.link (Press pad old lifted)
                    )

                _ ->
                    ( { model | banks = Dict.insert pad number model.banks }, Cmd.none )

        PadTouched pad { x, y } ->
            let
                number =
                    bank pad model
            in
            if Set.member ( pad, number ) model.echo.used.pads then
                let
                    touch =
                        { x = x, y = y, held = True }
                in
                ( { model | pads = Dict.insert ( pad, number ) touch model.pads }, send model.link (Press pad number touch) )

            else
                ( model, Cmd.none )

        PadReleased pad ->
            let
                number =
                    bank pad model
            in
            case Dict.get ( pad, number ) model.pads of
                Just touch ->
                    let
                        lifted =
                            { touch | held = False }
                    in
                    ( { model | pads = Dict.insert ( pad, number ) lifted model.pads }, send model.link (Press pad number lifted) )

                Nothing ->
                    ( model, Cmd.none )

        SliderMoved number value ->
            if Set.member number model.echo.used.sliders then
                ( { model | sliders = Dict.insert number value model.sliders }, send model.link (Slide number value) )

            else
                ( model, Cmd.none )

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


bank : Int -> Model -> Int
bank pad model =
    let
        chosen =
            Maybe.withDefault 0 (Dict.get pad model.banks)
    in
    if Set.member ( pad, chosen ) model.echo.used.pads then
        chosen

    else
        Set.toList model.echo.used.pads
            |> List.filter (\( owner, _ ) -> owner == pad)
            |> List.head
            |> Maybe.map Tuple.second
            |> Maybe.withDefault chosen



-- VIEW


view : Model -> Html Msg
view model =
    div
        [ class "dark fixed inset-0 flex touch-none flex-col gap-2.5 bg-[#3b3b3b] font-sans text-white select-none [-webkit-tap-highlight-color:transparent] [-webkit-touch-callout:none]"
        , class "pt-[max(0.75rem,env(safe-area-inset-top))] pr-[max(0.75rem,env(safe-area-inset-right))] pb-[max(0.75rem,env(safe-area-inset-bottom))] pl-[max(0.75rem,env(safe-area-inset-left))]"
        ]
        ((case ( model.link, model.deck ) of
            ( Linked _, Pads ) ->
                [ div [ class "grid min-h-0 flex-1 grid-cols-1 gap-2.5 landscape:grid-cols-2" ] (List.map (surface model) [ 0, 1 ]) ]

            ( Linked _, Sliders ) ->
                [ div [ class "grid min-h-0 flex-1 grid-cols-10 gap-1.5 landscape:gap-2.5" ]
                    (List.map (\number -> fader (Set.member number model.echo.used.sliders) number (Maybe.withDefault 0 (Dict.get number model.sliders))) (List.range 0 9))
                , keys model
                ]

            _ ->
                [ dial model.link, keys model ]
         )
            ++ [ case ( model.link, model.camera ) of
                    ( Linked _, Jammed error ) ->
                        p [ class "truncate text-center text-xs text-[#f7e300]" ] [ text ("Camera: " ++ error) ]

                    _ ->
                        text ""
               , div [ class "flex h-14 items-stretch gap-2.5 border-t border-white/30 pt-2.5" ]
                    [ decks model
                    , lens model
                    , div [ class "flex-1" ] []
                    , tapper model
                    ]
               ]
        )


legend : String
legend =
    "text-[9px] font-medium tracking-[0.08em] text-white/70 uppercase"


well : String
well =
    "rounded-xs border border-[#1c1c1c] bg-[#2a2a2a]"


plate : Bool -> String
plate lit =
    if lit then
        "border-[#f7e300] border-b-4 border-b-[#a89b00] bg-[#f7e300] text-black"

    else
        "border-[#1c1c1c] bg-[#2a2a2a] text-white/85"


dial : Link -> Html msg
dial link =
    div [ class well, class "flex min-h-0 flex-1 flex-col items-center justify-center gap-3 px-8 text-center", attribute "role" "status" ]
        (case link of
            Dialing { digits, error } ->
                [ p [ class "text-[11px] leading-relaxed font-medium tracking-[0.08em] text-white/70 uppercase" ] [ text "Enter the code shown on your computer" ]
                , p [ class "font-mono text-4xl tracking-[0.3em] text-[#6effd6] tabular-nums" ] [ text (String.padRight 4 '·' digits) ]
                , p [ class "min-h-4 text-xs text-[#f7e300]" ] [ text (Maybe.withDefault "" error) ]
                ]

            _ ->
                [ p [ class "animate-pulse text-xs tracking-[0.08em] text-[#6effd6] uppercase" ] [ text "Linking" ] ]
        )


decks : Model -> Html Msg
decks model =
    div
        [ class "relative grid w-44 min-w-0 grid-cols-2 rounded-xs border border-[#1c1c1c] bg-[#2a2a2a] p-1"
        , attribute "role" "tablist"
        ]
        [ span
            [ class "absolute inset-y-1 left-1 w-[calc(50%-0.25rem)] rounded-xs bg-[#4f4f4f] transition-transform duration-200 ease-out"
            , classList [ ( "translate-x-full", model.deck == Pads ) ]
            ]
            []
        , deck model Sliders "Sliders" Phosphor.faders
        , deck model Pads "Pads" Phosphor.crosshairSimple
        ]


deck : Model -> Deck -> String -> Phosphor.Icon -> Html Msg
deck model target label icon =
    button
        [ type_ "button"
        , class "relative flex min-w-0 items-center justify-center gap-1.5 text-[11px] font-medium tracking-[0.04em] uppercase outline-none transition-colors duration-200 disabled:opacity-40"
        , class
            (if model.deck == target then
                "text-white"

             else
                "text-white/60"
            )
        , attribute "role" "tab"
        , attribute "aria-selected" (flag (model.deck == target))
        , disabled (unlinked model.link)
        , on "pointerdown" (Decode.succeed (DeckPressed target))
        ]
        [ span [ class "hidden shrink-0 landscape:block" ] [ icon Phosphor.Bold |> Phosphor.withClass "size-4" |> Phosphor.toHtml [] ]
        , text label
        ]


unlinked : Link -> Bool
unlinked link =
    case link of
        Linked _ ->
            False

        _ ->
            True


lens : Model -> Html Msg
lens model =
    button
        [ type_ "button"
        , class "flex w-11 shrink-0 items-center justify-center rounded-xs border outline-none transition-[background-color,box-shadow,color] duration-150 disabled:opacity-40"
        , class (plate (model.camera == Rolling))
        , classList [ ( "animate-pulse", model.camera == Starting ) ]
        , attribute "aria-label"
            (case model.camera of
                Rolling ->
                    "Stop the camera"

                _ ->
                    "Start the camera"
            )
        , disabled (unlinked model.link)
        , on "pointerdown" (Decode.succeed CameraPressed)
        ]
        [ Phosphor.videoCamera Phosphor.Regular |> Phosphor.withClass "size-5" |> Phosphor.toHtml [] ]


surface : Model -> Int -> Html Msg
surface model pad =
    let
        name =
            if pad == 0 then
                "Pad A"

            else
                "Pad B"

        active =
            bank pad model

        { x, y, held } =
            Maybe.withDefault { x = 0.5, y = 0.5, held = False } (Dict.get ( pad, active ) model.pads)

        left =
            style "left" (percent x)

        top =
            style "top" (percent (1 - y))
    in
    div [ class "flex min-h-0 flex-col gap-2.5" ]
        [ div
            [ class well
            , class "relative min-h-0 flex-1 overflow-hidden transition-opacity duration-200 [&_*]:pointer-events-none"
            , classList [ ( "opacity-30", not (Set.member ( pad, active ) model.echo.used.pads) ) ]
            , attribute "aria-disabled" (flag (not (Set.member ( pad, active ) model.echo.used.pads)))
            , style "background-image" "radial-gradient(rgb(255 255 255 / 0.1) 1px, transparent 1px)"
            , style "background-size" "22px 22px"
            , style "background-position" "center"
            , attribute "aria-label" name
            , on "pointerdown" (touched pad)
            , on "pointermove" (touched pad)
            , on "pointerup" (Decode.succeed (PadReleased pad))
            , on "pointercancel" (Decode.succeed (PadReleased pad))
            ]
            [ span [ class legend, class "absolute inset-x-0 top-2.5 text-center" ] [ text name ]
            , div [ class "absolute inset-y-0 w-px bg-[#6effd6]/30", classList [ ( "hidden", not held ) ], left ] []
            , div [ class "absolute inset-x-0 h-px bg-[#6effd6]/30", classList [ ( "hidden", not held ) ], top ] []
            , div
                [ class "absolute size-12 -translate-1/2 transition-[opacity,filter] duration-300"
                , class
                    (if held then
                        "opacity-100"

                     else
                        "opacity-70"
                    )
                , left
                , top
                ]
                [ span [ class "absolute inset-y-0 left-1/2 w-px -translate-x-1/2 bg-[#6effd6]" ] []
                , span [ class "absolute inset-x-0 top-1/2 h-px -translate-y-1/2 bg-[#6effd6]" ] []
                , span [ class "absolute top-1/2 left-1/2 size-3.5 -translate-1/2 rounded-full border-2 border-[#6effd6] bg-[#2a2a2a]" ] []
                ]
            ]
        , div [ class "grid grid-cols-5 gap-1.5 landscape:gap-2.5" ]
            (List.map
                (\number ->
                    button
                        [ type_ "button"
                        , class tile
                        , class
                            (if number == active then
                                "border-[#6effd6] bg-[#2a2a2a] text-white"

                             else
                                plate False
                            )
                        , attribute "aria-label" (name ++ " bank " ++ String.fromInt number)
                        , attribute "aria-pressed" (flag (number == active))
                        , disabled (not (Set.member ( pad, number ) model.echo.used.pads))
                        , on "pointerdown" (Decode.succeed (BankPressed pad number))
                        ]
                        [ text (String.fromInt number) ]
                )
                (List.range 0 4)
            )
        ]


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


keys : Model -> Html Msg
keys model =
    div [ class "grid grid-cols-10 gap-1.5 landscape:gap-2.5" ] (List.map (key model) (List.range 0 9))


key : Model -> Int -> Html Msg
key model number =
    let
        lit =
            Set.member number model.echo.switches
    in
    button
        [ type_ "button"
        , class tile
        , class (plate lit)
        , attribute "aria-label"
            (case model.link of
                Linked _ ->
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
        , disabled (not (unlinked model.link || Set.member number model.echo.used.switches))
        , on "pointerdown" (Decode.succeed (KeyPressed number))
        ]
        [ text (String.fromInt number) ]


tapper : Model -> Html Msg
tapper model =
    let
        tap =
            on "pointerdown" (Decode.map TapPressed (Decode.field "timeStamp" Decode.float))
    in
    case model.link of
        Linked _ ->
            button
                [ type_ "button"
                , class "flex shrink-0 items-center gap-2 rounded-xs border px-3.5 outline-none active:brightness-110"
                , class (plate True)
                , attribute "aria-label" "Tap"
                , tap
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

        _ ->
            button
                [ type_ "button"
                , class "flex shrink-0 items-center rounded-xs border px-4 text-[11px] font-medium tracking-[0.04em] uppercase outline-none active:brightness-125"
                , class (plate False)
                , attribute "aria-label" "Clear"
                , tap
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


touched : Int -> Decode.Decoder Msg
touched pad =
    pressed
        (Decode.map4 (\x y width height -> PadTouched pad { x = clamp 0 1 (x / width), y = clamp 0 1 (1 - y / height) })
            (Decode.field "offsetX" Decode.float)
            (Decode.field "offsetY" Decode.float)
            (Decode.at [ "currentTarget", "clientWidth" ] Decode.float)
            (Decode.at [ "currentTarget", "clientHeight" ] Decode.float)
        )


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
