module Main exposing (Model, Msg, main)

import Browser
import Browser.Dom
import Browser.Events
import Html exposing (Html, canvas, div, footer, span, text, textarea)
import Html.Attributes exposing (class, height, id, spellcheck, value, width)
import Html.Events exposing (onInput, preventDefaultOn)
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as Decode
import Task
import Uniform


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
    , width : Int
    , height : Int
    , time : Float
    , mouse : { x : Float, y : Float }
    , gpu : Gpu
    }


{-| `handle` and `pipeline` are WebGPU objects, opaque to Elm. A shader that fails to compile
leaves the last good `pipeline` on screen and sets `error`.
-}
type Gpu
    = Acquiring
    | Unavailable String
    | Acquired { handle : Decode.Value, pipeline : Maybe Decode.Value, uniforms : List Uniform.Uniform, error : Maybe String }


init : Decode.Value -> ( Model, Cmd Msg )
init _ =
    ( { code = shader
      , width = 0
      , height = 0
      , time = 0
      , mouse = { x = 0, y = 0 }
      , gpu = Acquiring
      }
    , Cmd.batch
        [ acquire
        , Task.perform (\{ viewport } -> Resized (round viewport.width) (round viewport.height)) Browser.Dom.getViewport
        ]
    )


shader : String
shader =
    """struct Uniforms {
    resolution: vec2f, // @resolution
    time: f32,         // @time
    mouse: vec2u,      // @mouse
}

@group(0) @binding(0) var<uniform> u: Uniforms;

@vertex
fn vertex(@builtin(vertex_index) i: u32) -> @builtin(position) vec4f {
    let corner = vec2f(f32((i << 1) & 2), f32(i & 2));
    return vec4f(corner * 2 - 1, 0, 1);
}

fn circle(point: vec2f, angle: f32) -> f32 {
  let center = 0.12 * vec2f(cos(angle), sin(angle));
  return step(length(point - center), 0.2);
}

@fragment
fn fragment(@builtin(position) position: vec4f) -> @location(0) vec4f {
  let point = (position.xy - vec2f(u.mouse)) / u.resolution.y;
  let c = circle(point, u.time);
  let m = circle(point, u.time + 2.0944);
  let y = circle(point, u.time + 4.1888);
  let ink = mix(vec3f(1), vec3f(0, 1, 1), c) * mix(vec3f(1), vec3f(1, 0, 1), m) * mix(vec3f(1), vec3f(1, 1, 0), y);
  return vec4f(ink * max(c, max(m, y)), 1);
}
"""


acquire : Cmd Msg
acquire =
    InteropPorts.fromElm (Interop.AcquireGpu { canvas = "canvas" })



-- UPDATE


type Msg
    = Resized Int Int
    | CodeChanged String
    | RenderPressed
    | Ticked Float
    | MouseMoved Float Float
    | GotInterop (Result Decode.Error Interop.ToElm)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Resized width height ->
            ( { model | width = width, height = height }, Cmd.none )

        CodeChanged code ->
            ( { model | code = code }, Cmd.none )

        RenderPressed ->
            case model.gpu of
                Acquired { handle } ->
                    ( model, InteropPorts.fromElm (Interop.CompileShader { gpu = handle, code = model.code }) )

                _ ->
                    ( model, Cmd.none )

        Ticked delta ->
            let
                time =
                    model.time + delta / 1000
            in
            ( { model | time = time }
            , case model.gpu of
                Acquired { handle, pipeline, uniforms } ->
                    case pipeline of
                        Just compiled ->
                            InteropPorts.fromElm
                                (Interop.Draw
                                    { gpu = handle
                                    , pipeline = compiled
                                    , uniforms =
                                        List.map
                                            (\{ offset, scalar, count, source } ->
                                                { offset = offset
                                                , scalar = scalar
                                                , values =
                                                    List.take count
                                                        (case source of
                                                            Uniform.Mouse ->
                                                                [ model.mouse.x, model.mouse.y ]

                                                            Uniform.Resolution ->
                                                                [ toFloat model.width, toFloat model.height ]

                                                            Uniform.Time ->
                                                                [ time ]
                                                        )
                                                }
                                            )
                                            uniforms
                                    }
                                )

                        Nothing ->
                            Cmd.none

                _ ->
                    Cmd.none
            )

        MouseMoved x y ->
            ( { model | mouse = { x = x, y = y } }, Cmd.none )

        GotInterop (Ok (Interop.AcquireGpuOk { gpu })) ->
            ( { model | gpu = Acquired { handle = gpu, pipeline = Nothing, uniforms = [], error = Nothing } }
            , InteropPorts.fromElm (Interop.CompileShader { gpu = gpu, code = model.code })
            )

        GotInterop (Ok (Interop.AcquireGpuErr { error })) ->
            ( { model | gpu = Unavailable error }, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderOk { pipeline, code })) ->
            case model.gpu of
                Acquired acquired ->
                    ( { model | gpu = Acquired { acquired | pipeline = Just pipeline, uniforms = Uniform.parse code, error = Nothing } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderErr { error })) ->
            case model.gpu of
                Acquired acquired ->
                    ( { model | gpu = Acquired { acquired | error = Just error } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        -- A lost device can't be used again, a new one can be acquired.
        GotInterop (Ok (Interop.GpuLost _)) ->
            ( { model | gpu = Acquiring }, acquire )

        GotInterop (Err _) ->
            ( model, Cmd.none )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Sub.map GotInterop InteropPorts.toElm
        , Browser.Events.onResize Resized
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
    div [ class "fixed inset-0 flex flex-col bg-black font-mono text-white" ]
        [ canvas [ id "canvas", width model.width, height model.height, class "absolute inset-0 size-full" ] []
        , textarea
            [ class "relative flex-1 resize-none bg-black/40 p-4 text-sm outline-none"
            , spellcheck False
            , value model.code
            , onInput CodeChanged
            , preventDefaultOn "keydown" renderKey
            ]
            []
        , footer [ class "relative flex justify-between gap-4 bg-black/80 px-4 py-1 text-xs" ]
            [ status model.gpu
            , span [ class "shrink-0 text-white/60" ] [ text "⌘↵ render" ]
            ]
        ]


{-| Cmd + Enter. Any other key fails the decoder, so it is left alone.
-}
renderKey : Decode.Decoder ( Msg, Bool )
renderKey =
    Decode.map2 Tuple.pair
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "key" Decode.string)
        |> Decode.andThen
            (\pressed ->
                if pressed == ( True, "Enter" ) then
                    Decode.succeed ( RenderPressed, True )

                else
                    Decode.fail "not cmd + enter"
            )


status : Gpu -> Html msg
status gpu =
    case gpu of
        Acquiring ->
            span [] [ text "acquiring gpu…" ]

        Unavailable error ->
            span [ class "text-red-400" ] [ text ("webgpu unavailable: " ++ error) ]

        Acquired { pipeline, error } ->
            case ( error, pipeline ) of
                ( Just message, _ ) ->
                    span [ class "whitespace-pre-wrap text-red-400" ] [ text message ]

                ( Nothing, Nothing ) ->
                    span [] [ text "compiling…" ]

                ( Nothing, Just _ ) ->
                    span [ class "text-green-400" ] [ text "ok" ]
