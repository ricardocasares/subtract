module Main exposing (Model, Msg, main)

import Browser
import Browser.Dom
import Browser.Events
import Codex
import Html exposing (Html, button, canvas, div, footer, pre, span, text, textarea)
import Html.Attributes exposing (attribute, class, disabled, height, href, id, rel, spellcheck, target, title, type_, value, width)
import Html.Events exposing (custom, onClick, onInput)
import Html.Lazy
import Http
import Indent
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as Decode
import Json.Encode as Encode
import Phosphor
import Process
import Task
import UI.Button as Button
import UI.DropdownMenu as DropdownMenu
import UI.Separator as Separator
import UI.Spinner as Spinner
import Uniform
import Wgsl


main : Program Decode.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type alias Model =
    { code : String
    , rendered : String
    , option : Bool
    , width : Int
    , height : Int
    , time : Float
    , mouse : { x : Float, y : Float }
    , cam : Input
    , mic : Input
    , gpu : Gpu
    , openai : OpenAi
    , preference : Preference
    }


type OpenAi
    = SignedOut
    | Requesting
    | Linking Codex.Code
    | Authenticating { code : Codex.Code, polls : Int, copied : Bool }
    | Exchanging
    | Fetching Codex.Session
    | SignedIn Chosen
    | Refused String


type alias Preference =
    { model : Maybe String
    , effort : Maybe String
    , fast : Bool
    }


type alias Chosen =
    { session : Codex.Session
    , models : List Codex.Model
    , model : Codex.Model
    , effort : Maybe String
    , fast : Bool
    }


type alias Input =
    { stream : Stream
    , device : Maybe String
    , devices : List { id : String, label : String }
    }


type Stream
    = Closed
    | Opening
    | Open Decode.Value
    | Failed String


{-| `handle` and `pipeline` are WebGPU objects, opaque to Elm. A shader that fails to compile
leaves the last good `pipeline` on screen and sets `error`.
-}
type Gpu
    = Acquiring
    | Unavailable String
    | Acquired { handle : Decode.Value, pipeline : Maybe Decode.Value, uniforms : List Uniform.Uniform, bindings : List Uniform.Binding, error : Maybe String }


init : Decode.Value -> ( Model, Cmd Msg )
init _ =
    ( { code = shader
      , rendered = shader
      , option = False
      , width = 0
      , height = 0
      , time = 0
      , mouse = { x = 0, y = 0 }
      , cam = { stream = Closed, device = Nothing, devices = [] }
      , mic = { stream = Closed, device = Nothing, devices = [] }
      , gpu = Acquiring
      , openai = SignedOut
      , preference = { model = Nothing, effort = Nothing, fast = False }
      }
    , Cmd.batch
        [ acquire
        , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.settings })
        , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.session })
        , Task.perform (\{ viewport } -> Resized (round viewport.width) (round viewport.height)) Browser.Dom.getViewport
        ]
    )


keys : { settings : String, session : String }
keys =
    { settings = "openai.settings", session = "openai.session" }


shader : String
shader =
    """struct Uniforms {
    resolution: vec2f, // @resolution
    time: f32,         // @time
    mouse: vec2u,      // @mouse
    volume: f32,       // @volume
    bands: vec3f,      // @bands
}

@group(0) @binding(0) var<uniform> u: Uniforms;
@group(0) @binding(1) var cam: texture_external; // @cam
@group(0) @binding(2) var bilinear: sampler;     // @sampler

@vertex
fn vertex(@builtin(vertex_index) i: u32) -> @builtin(position) vec4f {
    let corner = vec2f(f32((i << 1) & 2), f32(i & 2));
    return vec4f(corner * 2 - 1, 0, 1);
}

fn orbit(angle: f32, radius: f32) -> vec2f {
    return radius * vec2f(cos(angle), sin(angle));
}

fn circle(point: vec2f, center: vec2f, level: f32) -> f32 {
    return step(length(point - center), 0.15 + 0.3 * level);
}

fn brightness(pixel: vec2f) -> f32 {
    let size = vec2f(textureDimensions(cam));
    let scale = max(u.resolution.x / size.x, u.resolution.y / size.y);
    let uv = (pixel - 0.5 * u.resolution) / (size * scale) + 0.5;
    let color = 1 - textureSampleBaseClampToEdge(cam, bilinear, vec2f(1 - uv.x, uv.y)).rgb;
    return dot(color, vec3f(0.299, 0.587, 0.114));
}

@fragment
fn fragment(@builtin(position) position: vec4f) -> @location(0) vec4f {
    let person = smoothstep(0.35, 0.45, brightness(position.xy));
    let cell = floor(position.xy / 12) * 12 + 6;

    let point = (position.xy - vec2f(u.mouse)) / u.resolution.y;
    let spread = 0.09 + 0.5 * u.volume;
    let c = circle(point, orbit(u.time, spread), u.bands.x);
    let m = circle(point, orbit(u.time + 2.0944, spread), u.bands.y);
    let y = circle(point, orbit(u.time + 4.1888, spread), u.bands.z);

    let ink = mix(vec3f(1), vec3f(0, 1, 1), c) * mix(vec3f(1), vec3f(1, 0, 1), m) * mix(vec3f(1), vec3f(1, 1, 0), y);
    let paper = max(person, max(c, max(m, y)));
    let dots = person * step(length(position.xy - cell), 6 * sqrt(abs(paper - brightness(cell))));
    return vec4f(ink * abs(paper - dots), 1);
}
"""


type Action
    = Keep
    | Acquire String
    | Release Decode.Value


sync : Bool -> Input -> ( Input, Action )
sync used input =
    case ( used, input.device, input.stream ) of
        ( False, _, Open value ) ->
            ( { input | stream = Closed }, Release value )

        ( False, _, _ ) ->
            ( { input | stream = Closed }, Keep )

        ( True, Just device, Closed ) ->
            ( { input | stream = Opening }, Acquire device )

        ( True, Just device, Failed _ ) ->
            ( { input | stream = Opening }, Acquire device )

        _ ->
            ( input, Keep )


settle : Model -> ( Model, Cmd Msg )
settle model =
    let
        used =
            usage model.gpu

        ( cam, camAction ) =
            sync used.cam model.cam

        ( mic, micAction ) =
            sync used.mic model.mic
    in
    ( { model | cam = cam, mic = mic }, Cmd.batch [ camCmd camAction, micCmd micAction ] )


usage : Gpu -> { cam : Bool, mic : Bool }
usage gpu =
    case gpu of
        Acquired { uniforms, bindings } ->
            { cam = List.any (\{ resource } -> resource == Uniform.Cam) bindings
            , mic = List.any (\{ source } -> source == Uniform.Volume || source == Uniform.Bands) uniforms
            }

        _ ->
            { cam = False, mic = False }


camCmd : Action -> Cmd Msg
camCmd action =
    case action of
        Keep ->
            Cmd.none

        Acquire device ->
            InteropPorts.fromElm (Interop.AcquireCam { device = device })

        Release cam ->
            InteropPorts.fromElm (Interop.ReleaseCam { cam = cam })


micCmd : Action -> Cmd Msg
micCmd action =
    case action of
        Keep ->
            Cmd.none

        Acquire device ->
            InteropPorts.fromElm (Interop.AcquireMic { device = device })

        Release mic ->
            InteropPorts.fromElm (Interop.ReleaseMic { mic = mic })


acquire : Cmd Msg
acquire =
    InteropPorts.fromElm (Interop.AcquireGpu { canvas = "canvas" })


compile : Decode.Value -> String -> Cmd Msg
compile gpu code =
    let
        bindings =
            Uniform.bindings code
    in
    InteropPorts.fromElm
        (Interop.CompileShader
            { gpu = gpu
            , code = code
            , cams =
                List.filterMap
                    (\{ binding, resource } ->
                        case resource of
                            Uniform.Cam ->
                                Just binding

                            Uniform.Sampler ->
                                Nothing
                    )
                    bindings
            , samplers = samplers bindings
            }
        )


samplers : List Uniform.Binding -> List Int
samplers bindings =
    List.filterMap
        (\{ binding, resource } ->
            case resource of
                Uniform.Sampler ->
                    Just binding

                Uniform.Cam ->
                    Nothing
        )
        bindings



-- UPDATE


type Msg
    = Resized Int Int
    | CodeChanged String
    | RenderPressed
    | TabPressed Indent.Edit
    | Ticked Float
    | MouseMoved Float Float
    | CamPressed
    | MicPressed
    | OptionChanged Bool
    | KeyRepeated
    | CyclePressed Interop.Kind
    | OpenAiPressed
    | CodePressed
    | GotCode (Result String Codex.Code)
    | PollDue
    | Polled (Result String (Maybe Codex.Grant))
    | GotSession (Result String Codex.Session)
    | GotModels (Result String (List Codex.Model))
    | ModelPicked Codex.Model
    | EffortPicked String
    | FastPressed
    | LogoutPressed
    | GotInterop (Result Decode.Error Interop.ToElm)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Resized width height ->
            ( { model | width = width, height = height }, Cmd.none )

        CodeChanged code ->
            ( { model | code = code }
            , case model.gpu of
                Acquired { handle } ->
                    compile handle code

                _ ->
                    Cmd.none
            )

        TabPressed change ->
            ( model, InteropPorts.fromElm (Interop.ReplaceText change) )

        RenderPressed ->
            case ( model.gpu, applicable model ) of
                ( Acquired { handle }, True ) ->
                    ( { model | rendered = model.code }, compile handle model.code )

                _ ->
                    ( model, Cmd.none )

        Ticked delta ->
            let
                time =
                    model.time + delta / 1000
            in
            ( { model | time = time }
            , case model.gpu of
                Acquired { handle, pipeline, uniforms, bindings } ->
                    case pipeline of
                        Just compiled ->
                            let
                                cams =
                                    List.filterMap
                                        (\{ binding, resource } ->
                                            case resource of
                                                Uniform.Cam ->
                                                    case model.cam.stream of
                                                        Open cam ->
                                                            Just { binding = binding, cam = cam }

                                                        _ ->
                                                            Nothing

                                                Uniform.Sampler ->
                                                    Nothing
                                        )
                                        bindings
                            in
                            if List.length cams + List.length (samplers bindings) == List.length bindings then
                                InteropPorts.fromElm
                                    (Interop.Draw
                                        { gpu = handle
                                        , pipeline = compiled
                                        , uniforms =
                                            List.filterMap
                                                (\{ offset, scalar, count, source } ->
                                                    Maybe.map (\values -> { offset = offset, scalar = scalar, values = List.take count values })
                                                        (case source of
                                                            Uniform.Mouse ->
                                                                Just [ model.mouse.x, model.mouse.y ]

                                                            Uniform.Resolution ->
                                                                Just [ toFloat model.width, toFloat model.height ]

                                                            Uniform.Time ->
                                                                Just [ time ]

                                                            _ ->
                                                                Nothing
                                                        )
                                                )
                                                uniforms
                                        , volumes = audio Uniform.Volume 1 model.mic uniforms
                                        , bands = audio Uniform.Bands 3 model.mic uniforms
                                        , cams = cams
                                        , samplers = samplers bindings
                                        }
                                    )

                            else
                                Cmd.none

                        Nothing ->
                            Cmd.none

                _ ->
                    Cmd.none
            )

        MouseMoved x y ->
            ( { model | mouse = { x = x, y = y } }, Cmd.none )

        CamPressed ->
            ( model, InteropPorts.fromElm (Interop.ListDevices { kind = Interop.Cam }) )

        MicPressed ->
            ( model, InteropPorts.fromElm (Interop.ListDevices { kind = Interop.Mic }) )

        OptionChanged held ->
            ( { model | option = held }, Cmd.none )

        KeyRepeated ->
            ( model, Cmd.none )

        CyclePressed kind ->
            case ( model.option, kind ) of
                ( True, Interop.Cam ) ->
                    update CamPressed model

                ( True, Interop.Mic ) ->
                    update MicPressed model

                ( False, _ ) ->
                    ( model, Cmd.none )

        OpenAiPressed ->
            ( { model | openai = Requesting }, ask GotCode Codex.askCode )

        GotCode (Ok code) ->
            ( { model | openai = Linking code }, Cmd.none )

        CodePressed ->
            case model.openai of
                Linking code ->
                    ( { model | openai = Authenticating { code = code, polls = ceiling (15 * 60 / code.interval), copied = True } }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.Copy { text = code.user }), wait code ]
                    )

                _ ->
                    ( model, Cmd.none )

        PollDue ->
            case model.openai of
                Authenticating { code } ->
                    ( model, ask Polled (Codex.poll code) )

                _ ->
                    ( model, Cmd.none )

        Polled (Ok Nothing) ->
            case model.openai of
                Authenticating ({ code, polls } as authenticating) ->
                    if polls <= 1 then
                        ( { model | openai = Refused "The code expired." }, Cmd.none )

                    else
                        ( { model | openai = Authenticating { authenticating | polls = polls - 1 } }, wait code )

                _ ->
                    ( model, Cmd.none )

        Polled (Ok (Just grant)) ->
            ( { model | openai = Exchanging }, ask GotSession (Codex.exchange grant) )

        GotSession (Ok session) ->
            ( { model | openai = Fetching session }
            , Cmd.batch
                [ InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.session, value = Just (Codex.encode session) })
                , ask GotModels (Codex.models session)
                ]
            )

        GotModels (Ok models) ->
            case ( model.openai, List.filter (\{ slug } -> Just slug == model.preference.model) models ++ models ) of
                ( Fetching session, chosen :: _ ) ->
                    ( { model | openai = SignedIn { session = session, models = models, model = chosen, effort = level model.preference.effort chosen, fast = model.preference.fast } }, Cmd.none )

                ( Fetching _, [] ) ->
                    ( { model | openai = Refused "No models to pick." }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotCode (Err error) ->
            ( { model | openai = Refused error }, Cmd.none )

        Polled (Err error) ->
            ( { model | openai = Refused error }, Cmd.none )

        GotSession (Err error) ->
            ( { model | openai = Refused error }, Cmd.none )

        GotModels (Err error) ->
            ( { model | openai = Refused error }, Cmd.none )

        ModelPicked picked ->
            choose (\chosen -> { chosen | model = picked, effort = level chosen.effort picked }) model

        EffortPicked picked ->
            choose (\chosen -> { chosen | effort = Just picked }) model

        FastPressed ->
            choose (\chosen -> { chosen | fast = not chosen.fast }) model

        LogoutPressed ->
            ( { model | openai = SignedOut }
            , InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.session, value = Nothing })
            )

        GotInterop (Ok (Interop.AcquireGpuOk { gpu })) ->
            ( { model | rendered = model.code, gpu = Acquired { handle = gpu, pipeline = Nothing, uniforms = [], bindings = [], error = Nothing } }
            , compile gpu model.code
            )

        GotInterop (Ok (Interop.AcquireGpuErr { error })) ->
            ( { model | gpu = Unavailable error }, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderOk { pipeline, code })) ->
            case model.gpu of
                Acquired acquired ->
                    let
                        checked =
                            if code == model.code then
                                { acquired | error = Nothing }

                            else
                                acquired
                    in
                    if code == model.rendered then
                        settle { model | gpu = Acquired { checked | pipeline = Just pipeline, uniforms = Uniform.parse code, bindings = Uniform.bindings code } }

                    else
                        ( { model | gpu = Acquired checked }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderErr { code, error })) ->
            case ( model.gpu, code == model.code ) of
                ( Acquired acquired, True ) ->
                    ( { model | gpu = Acquired { acquired | error = Just error } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        -- A lost device can't be used again, a new one can be acquired.
        GotInterop (Ok (Interop.GpuLost _)) ->
            ( { model | gpu = Acquiring }, acquire )

        GotInterop (Ok (Interop.ListDevicesOk { kind, devices })) ->
            case kind of
                Interop.Cam ->
                    let
                        ( closed, action ) =
                            sync False model.cam

                        ( settled, cmd ) =
                            settle { model | cam = { closed | device = next closed.device devices, devices = devices } }
                    in
                    ( settled, Cmd.batch [ camCmd action, cmd ] )

                Interop.Mic ->
                    let
                        ( closed, action ) =
                            sync False model.mic

                        ( settled, cmd ) =
                            settle { model | mic = { closed | device = next closed.device devices, devices = devices } }
                    in
                    ( settled, Cmd.batch [ micCmd action, cmd ] )

        GotInterop (Ok (Interop.ListDevicesErr { kind, error })) ->
            case kind of
                Interop.Cam ->
                    ( { model | cam = fail error model.cam }, Cmd.none )

                Interop.Mic ->
                    ( { model | mic = fail error model.mic }, Cmd.none )

        GotInterop (Ok (Interop.AcquireCamOk { device, cam })) ->
            let
                input =
                    model.cam
            in
            case ( input.stream, input.device == Just device ) of
                ( Opening, True ) ->
                    ( { model | cam = { input | stream = Open cam } }, Cmd.none )

                _ ->
                    ( model, camCmd (Release cam) )

        GotInterop (Ok (Interop.AcquireCamErr { device, error })) ->
            let
                input =
                    model.cam
            in
            case ( input.stream, input.device == Just device ) of
                ( Opening, True ) ->
                    ( { model | cam = { input | stream = Failed error } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.AcquireMicOk { device, mic })) ->
            let
                input =
                    model.mic
            in
            case ( input.stream, input.device == Just device ) of
                ( Opening, True ) ->
                    ( { model | mic = { input | stream = Open mic } }, Cmd.none )

                _ ->
                    ( model, micCmd (Release mic) )

        GotInterop (Ok (Interop.AcquireMicErr { device, error })) ->
            let
                input =
                    model.mic
            in
            case ( input.stream, input.device == Just device ) of
                ( Opening, True ) ->
                    ( { model | mic = { input | stream = Failed error } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadLocalStorageOk stored)) ->
            if stored.key == keys.settings then
                case Maybe.map (Decode.decodeString preference) stored.value of
                    Just (Ok decoded) ->
                        ( { model | preference = decoded }, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

            else
                case ( model.openai, Maybe.map Codex.decode stored.value ) of
                    ( SignedOut, Just (Ok session) ) ->
                        ( { model | openai = Fetching session }, ask GotModels (Codex.models session) )

                    _ ->
                        ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadLocalStorageErr _)) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteLocalStorageOk _)) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteLocalStorageErr _)) ->
            ( model, Cmd.none )

        GotInterop (Ok Interop.CopyOk) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.CopyErr _)) ->
            case model.openai of
                Authenticating authenticating ->
                    ( { model | openai = Authenticating { authenticating | copied = False } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Ok Interop.ReplaceTextOk) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.ReplaceTextErr _)) ->
            ( model, Cmd.none )

        GotInterop (Err _) ->
            ( model, Cmd.none )


ask : (Result String a -> Msg) -> Codex.Request a -> Cmd Msg
ask toMsg request =
    Http.request
        { method = request.method
        , headers = List.map (\( name, content ) -> Http.header name content) request.headers
        , url = request.url
        , body = Http.stringBody request.mime request.body
        , expect = Http.expectStringResponse toMsg request.expect
        , timeout = Nothing
        , tracker = Nothing
        }


wait : Codex.Code -> Cmd Msg
wait code =
    Task.perform (\_ -> PollDue) (Process.sleep (code.interval * 1000))


choose : (Chosen -> Chosen) -> Model -> ( Model, Cmd Msg )
choose change model =
    case model.openai of
        SignedIn chosen ->
            let
                changed =
                    change chosen
            in
            ( { model | openai = SignedIn changed }
            , InteropPorts.fromElm
                (Interop.WriteLocalStorage
                    { key = keys.settings
                    , value =
                        Just
                            (Encode.encode 0
                                (Encode.object
                                    [ ( "model", Encode.string changed.model.slug )
                                    , ( "effort", Maybe.withDefault Encode.null (Maybe.map Encode.string changed.effort) )
                                    , ( "fast", Encode.bool changed.fast )
                                    ]
                                )
                            )
                    }
                )
            )

        _ ->
            ( model, Cmd.none )


preference : Decode.Decoder Preference
preference =
    Decode.map3 Preference
        (Decode.field "model" (Decode.nullable Decode.string))
        (Decode.field "effort" (Decode.nullable Decode.string))
        (Decode.field "fast" Decode.bool)


level : Maybe String -> Codex.Model -> Maybe String
level current picked =
    List.head (List.filter (\effort -> Just effort == current) picked.efforts ++ List.filterMap identity [ picked.effort ] ++ picked.efforts)


applicable : Model -> Bool
applicable model =
    case model.gpu of
        Acquired { error } ->
            error == Nothing && model.code /= model.rendered

        _ ->
            False


next : Maybe String -> List { id : String, label : String } -> Maybe String
next current devices =
    case ( current, devices ) of
        ( _, [] ) ->
            Nothing

        ( Nothing, first :: _ ) ->
            Just first.id

        ( Just id, first :: rest ) ->
            if first.id == id then
                Maybe.map .id (List.head rest)

            else
                next current rest


fail : String -> Input -> Input
fail error input =
    case input.stream of
        Open _ ->
            input

        Opening ->
            input

        _ ->
            { input | stream = Failed error }


audio : Uniform.Source -> Int -> Input -> List Uniform.Uniform -> List { offset : Int, mic : Decode.Value }
audio wanted size input uniforms =
    case input.stream of
        Open mic ->
            List.filterMap
                (\{ offset, count, source } ->
                    if source == wanted && count >= size then
                        Just { offset = offset, mic = mic }

                    else
                        Nothing
                )
                uniforms

        _ ->
            []



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Sub.map GotInterop InteropPorts.toElm
        , Browser.Events.onResize Resized
        , Browser.Events.onKeyDown (Decode.oneOf [ rightOption True, cycle ])
        , Browser.Events.onKeyUp (rightOption False)
        , Browser.Events.onMouseMove (Decode.map2 MouseMoved (Decode.field "clientX" Decode.float) (Decode.field "clientY" Decode.float))
        , case model.gpu of
            Acquired _ ->
                Browser.Events.onAnimationFrameDelta Ticked

            _ ->
                Sub.none
        ]



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "dark fixed inset-0 flex flex-col bg-black font-mono text-white" ]
        [ canvas [ id "canvas", width model.width, height model.height, class "absolute inset-0 size-full" ] []
        , div [ class "relative flex-1 overflow-auto bg-black/40" ]
            [ div [ class "grid min-h-full grid-cols-1 text-sm break-words" ]
                [ Html.Lazy.lazy highlight model.code
                , textarea
                    [ class "col-start-1 row-start-1 resize-none overflow-hidden p-4 text-transparent caret-[#7aa2f7]/70 outline-none [caret-shape:block] selection:bg-[#515c7e]/50"
                    , spellcheck False
                    , value model.code
                    , onInput CodeChanged
                    , custom "keydown"
                        (Decode.oneOf
                            [ Decode.map (\msg -> { message = msg, stopPropagation = True, preventDefault = True }) cycle
                            , Decode.map (\( msg, prevent ) -> { message = msg, stopPropagation = False, preventDefault = prevent }) keydown
                            ]
                        )
                    ]
                    []
                ]
            ]
        , case status model of
            Broken message ->
                div [ class "pointer-events-none absolute top-4 right-4 max-w-md text-sm whitespace-pre-wrap text-red-400 [paint-order:stroke_fill] [-webkit-text-stroke:3px_black]" ] [ text message ]

            _ ->
                text ""
        , footer [ class "relative flex h-7 shrink-0 items-center justify-between gap-2 border-t bg-black px-1 font-sans text-sm text-foreground/80" ]
            [ div [ class "flex shrink-0 items-center gap-0.5" ]
                [ case status model of
                    Ready ->
                        span [ class "mx-1.5 size-2 rounded-full bg-green-400", title "ok" ] []

                    Busy message ->
                        span [ class "mx-1.5 size-2 rounded-full bg-yellow-400", title message ] []

                    Broken message ->
                        span [ class "mx-1.5 size-2 rounded-full bg-red-400", title message ] []
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , toggle Phosphor.videoCamera Phosphor.videoCameraSlash "camera" CamPressed (usage model.gpu).cam model.cam
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , toggle Phosphor.microphone Phosphor.microphoneSlash "microphone" MicPressed (usage model.gpu).mic model.mic
                ]
            , div [ class "flex shrink-0 items-center gap-0.5" ]
                [ provider model.openai
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , button
                    (Button.toAttributes (Button.new |> Button.ghost |> Button.extraSmall)
                        ++ [ class "rounded-sm! px-1.5! text-sm! font-normal!", type_ "button", title "Render", disabled (not (applicable model)), onClick RenderPressed ]
                    )
                    [ text "⌘↵" ]
                ]
            ]
        ]


highlight : String -> Html msg
highlight code =
    pre [ class "col-start-1 row-start-1 p-4 text-[#a9b1d6] whitespace-pre-wrap [paint-order:stroke_fill] [-webkit-text-stroke:3px_black]", attribute "aria-hidden" "true" ]
        (List.map
            (\( kind, part ) ->
                case kind of
                    Wgsl.Plain ->
                        text part

                    Wgsl.Comment ->
                        span [ class "text-[#565f89]" ] [ text part ]

                    Wgsl.Number ->
                        span [ class "text-[#ff9e64]" ] [ text part ]

                    Wgsl.Keyword ->
                        span [ class "text-[#bb9af7]" ] [ text part ]

                    Wgsl.Type ->
                        span [ class "text-[#2ac3de]" ] [ text part ]

                    Wgsl.Attribute ->
                        span [ class "text-[#e0af68]" ] [ text part ]

                    Wgsl.Call ->
                        span [ class "text-[#7aa2f7]" ] [ text part ]
            )
            (Wgsl.tokens code)
            ++ [ text "\n" ]
        )


provider : OpenAi -> Html Msg
provider openai =
    let
        logo =
            Phosphor.openAiLogo Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []

        plain words =
            Button.new |> Button.text words |> Button.ghost |> Button.extraSmall

        busy words =
            plain words |> Button.startIcon (Spinner.view [ class "size-3.5!" ]) |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", disabled True ]
    in
    case openai of
        SignedOut ->
            plain "Open AI" |> Button.startIcon logo |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", onClick OpenAiPressed ]

        Refused error ->
            plain "Open AI" |> Button.startIcon logo |> Button.destructive |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", onClick OpenAiPressed, title error ]

        Requesting ->
            busy "Open AI"

        Linking code ->
            plain code.user |> Button.startIcon logo |> Button.toAnchor [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", href Codex.verification, target "_blank", rel "noreferrer", onClick CodePressed ]

        Authenticating { code, copied } ->
            if copied then
                busy "Authenticating"

            else
                busy ("Authenticating " ++ code.user)

        Exchanging ->
            busy "Authenticating"

        Fetching _ ->
            busy "Fetching models"

        SignedIn { models, model, effort, fast } ->
            DropdownMenu.new
                |> DropdownMenu.id "openai"
                |> DropdownMenu.trigger (class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!" :: (Button.new |> Button.ghost |> Button.extraSmall |> Button.toAttributes)) [ logo, text model.name ]
                |> DropdownMenu.content
                    (List.concat
                        [ [ DropdownMenu.group
                                (DropdownMenu.label [ text "Model" ]
                                    :: List.map (\option -> DropdownMenu.radioItem (option == model) [ onClick (ModelPicked option) ] [ text option.name ]) models
                                )
                          , DropdownMenu.separator
                          ]
                        , if List.isEmpty model.efforts then
                            []

                          else
                            [ DropdownMenu.submenu
                                [ span [ class "flex-1" ] [ text "Thinking effort" ]
                                , span [ class "ps-4 text-xs text-muted-foreground capitalize" ] [ text (Maybe.withDefault "" effort) ]
                                ]
                                (List.map (\option -> DropdownMenu.radioItem (Just option == effort) [ onClick (EffortPicked option) ] [ span [ class "capitalize" ] [ text option ] ]) model.efforts)
                            ]
                        , [ if model.fast then
                                DropdownMenu.checkboxItem fast [ onClick FastPressed ] [ text "Fast mode" ]

                            else
                                DropdownMenu.checkboxItem False [] [ text "Fast mode" ] |> DropdownMenu.disabled
                          , DropdownMenu.separator
                          , DropdownMenu.item [ onClick LogoutPressed ] [ Phosphor.signOut Phosphor.Regular |> Phosphor.toHtml [], text "Logout" ]
                                |> DropdownMenu.destructive
                          ]
                        ]
                    )
                |> DropdownMenu.top
                |> DropdownMenu.alignEnd
                |> DropdownMenu.toHtml [ class "bg-black!" ]


toggle : Phosphor.Icon -> Phosphor.Icon -> String -> Msg -> Bool -> Input -> Html Msg
toggle on off name pressed used input =
    let
        chosen =
            List.indexedMap Tuple.pair input.devices
                |> List.filter (\( _, device ) -> Just device.id == input.device)
                |> List.head
    in
    button
        [ type_ "button"
        , class "flex h-6 items-center gap-1 rounded-sm px-1 tabular-nums outline-none hover:bg-muted"
        , class
            (case ( used, input.stream ) of
                ( True, Closed ) ->
                    "animate-pulse text-yellow-400"

                ( _, Open _ ) ->
                    "text-green-400"

                ( _, Failed _ ) ->
                    "text-red-400"

                _ ->
                    "hover:text-foreground"
            )
        , title (Maybe.withDefault ("no " ++ name) (Maybe.map (Tuple.second >> .label) chosen))
        , onClick pressed
        ]
        [ (case chosen of
            Just _ ->
                on

            Nothing ->
                off
          )
            Phosphor.Regular
            |> Phosphor.withClass "size-4"
            |> Phosphor.toHtml []
        , text (String.fromInt (Maybe.withDefault 0 (Maybe.map (Tuple.first >> (+) 1) chosen)))
        ]


{-| Cmd + Enter renders, Tab and Shift + Tab indent. Any other key fails the decoder, so it is left alone.
-}
keydown : Decode.Decoder ( Msg, Bool )
keydown =
    Decode.map2 Tuple.pair
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "key" Decode.string)
        |> Decode.andThen
            (\pressed ->
                case pressed of
                    ( True, "Enter" ) ->
                        Decode.succeed ( RenderPressed, True )

                    ( False, "Tab" ) ->
                        Decode.map4 (\back content start end -> ( TabPressed (Indent.tab back { value = content, start = start, end = end }), True ))
                            (Decode.field "shiftKey" Decode.bool)
                            (Decode.at [ "target", "value" ] Decode.string)
                            (Decode.at [ "target", "selectionStart" ] Decode.int)
                            (Decode.at [ "target", "selectionEnd" ] Decode.int)

                    _ ->
                        Decode.fail "not a shortcut"
            )


rightOption : Bool -> Decode.Decoder Msg
rightOption held =
    Decode.field "code" Decode.string
        |> Decode.andThen
            (\code ->
                if code == "AltRight" then
                    Decode.succeed (OptionChanged held)

                else
                    Decode.fail "not right option"
            )


cycle : Decode.Decoder Msg
cycle =
    Decode.map3 (\alt repeat code -> ( alt, repeat, code ))
        (Decode.field "altKey" Decode.bool)
        (Decode.field "repeat" Decode.bool)
        (Decode.field "code" Decode.string)
        |> Decode.andThen
            (\pressed ->
                case pressed of
                    ( True, False, "KeyC" ) ->
                        Decode.succeed (CyclePressed Interop.Cam)

                    ( True, False, "KeyM" ) ->
                        Decode.succeed (CyclePressed Interop.Mic)

                    ( True, True, "KeyC" ) ->
                        Decode.succeed KeyRepeated

                    ( True, True, "KeyM" ) ->
                        Decode.succeed KeyRepeated

                    _ ->
                        Decode.fail "not a shortcut"
            )


type Status
    = Ready
    | Busy String
    | Broken String


status : Model -> Status
status model =
    case model.gpu of
        Acquiring ->
            Busy "acquiring gpu…"

        Unavailable error ->
            Broken ("webgpu unavailable: " ++ error)

        Acquired { pipeline, error } ->
            case ( error, pipeline ) of
                ( Just message, _ ) ->
                    Broken message

                ( Nothing, Nothing ) ->
                    Busy "compiling…"

                ( Nothing, Just _ ) ->
                    case ( model.cam.stream, model.mic.stream, model.openai ) of
                        ( Failed message, _, _ ) ->
                            Broken ("cam: " ++ message)

                        ( _, Failed message, _ ) ->
                            Broken ("mic: " ++ message)

                        ( _, _, Refused message ) ->
                            Broken ("openai: " ++ message)

                        _ ->
                            let
                                used =
                                    usage model.gpu
                            in
                            case List.filterMap identity [ pending "camera" used.cam model.cam.stream, pending "microphone" used.mic model.mic.stream ] of
                                [] ->
                                    Ready

                                hints ->
                                    Busy (String.join ", " hints)


pending : String -> Bool -> Stream -> Maybe String
pending name used stream =
    case stream of
        Opening ->
            Just ("opening " ++ name ++ "…")

        Closed ->
            if used then
                Just ("pick a " ++ name)

            else
                Nothing

        _ ->
            Nothing
