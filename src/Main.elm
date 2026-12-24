module Main exposing (Cursors, Editor, File, Folder, Gpu, Help, Input, Link, Marks, Model, Msg(..), OpenAi, Page, Pick, Preference, Progress(..), Stream, Tap, Trap, init, main, update, view)

import Assist
import Browser
import Browser.Dom
import Browser.Events
import Browser.Navigation as Navigation
import Codex
import Cursor
import Dict
import Diff
import Html exposing (Html, button, canvas, dd, div, dl, dt, footer, input, pre, span, text, textarea)
import Html.Attributes exposing (attribute, class, classList, disabled, height, href, id, placeholder, rel, spellcheck, style, tabindex, target, type_, value, width)
import Html.Events exposing (custom, on, onClick, onInput, onMouseDown)
import Html.Keyed
import Html.Lazy
import Http
import Indent
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as Decode
import Json.Encode as Encode
import Phosphor
import Process
import Remote
import Set
import Task
import Time
import UI.Button as Button
import UI.Dialog as Dialog
import UI.DropdownMenu as DropdownMenu
import UI.Kbd as Kbd
import UI.Separator as Separator
import UI.Spinner as Spinner
import UI.Tooltip as Tooltip
import Uniform
import Url
import Url.Parser as Parser exposing ((</>))
import Wgsl


main : Program Decode.Value Model Msg
main =
    Browser.application
        { init = \flags url key -> init flags url (Just key)
        , update = update
        , view = \model -> { title = "subtract", body = [ view model ] }
        , subscriptions = subscriptions
        , onUrlRequest = LinkClicked
        , onUrlChange = always UrlChanged
        }



-- MODEL


type alias Model =
    { code : String
    , good : String
    , caret : Int
    , cursors : Cursors
    , history : List Marks
    , editor : Editor
    , hud : Int
    , help : Help
    , viewport : Maybe { width : Int, height : Int }
    , time : Float
    , mouse : { x : Float, y : Float }
    , cam : Input Interop.Cam
    , mic : Input Interop.Mic
    , tab : Stream { handle : Interop.Tab, audio : Interop.Sound }
    , tap : Tap
    , switches : Set.Set Int
    , page : Page
    , link : Link
    , key : Maybe Navigation.Key
    , visibility : Browser.Events.Visibility
    , pads : Dict.Dict Int Remote.Touch
    , sliders : Dict.Dict Int Float
    , trap : Trap
    , platform : Interop.Platform
    , gpu : Gpu
    , folder : Folder
    , file : File
    , pick : Pick
    , openai : OpenAi
    , preference : Preference
    }


{-| The textarea holds the `primary` selection, the `others` are drawn over it. They belong to
one `code`: the `history` has those an undo or a redo brings back with their code.
-}
type Cursors
    = Single
    | Multiple Marks
    | Seeking Cursor.Range


type alias Marks =
    { code : String
    , primary : Cursor.Range
    , others : List Cursor.Range
    }


type alias Tap =
    { times : List Float, bpm : Float, beat : Float }


type Page
    = Studio
    | Controller Remote.Model


type Link
    = Unlinked
    | Hosting String
    | Paused String
    | Linked Interop.Peer Feed


type Feed
    = Blank
    | Filmed


type Trap
    = Trapped
    | Released


type Editor
    = Shown
    | Covered


type Help
    = Summoned
    | Finding { query : String, place : Int }
    | Dismissed


type OpenAi
    = SignedOut
    | SigningIn Step
    | SignedIn Chosen
    | Refused String


type Step
    = Requesting
    | Linking Codex.Code
    | Authenticating { code : Codex.Code, polls : Int, clipboard : Clipboard }
    | Exchanging
    | Fetching Codex.Session


type Clipboard
    = Copying
    | Copied
    | Uncopied


type Assist
    = Resting
    | Capturing Question
    | Asking String
    | Proposed { base : String, plan : Assist.Plan }
    | Declined String


type alias Question =
    { prompt : String, code : String }


type alias Preference =
    { model : Maybe String
    , effort : Maybe String
    , speed : Codex.Speed
    }


type alias Chosen =
    { session : Codex.Session
    , models : List Codex.Model
    , model : Codex.Model
    , effort : Maybe String
    , speed : Codex.Speed
    , assist : Assist
    }


type Input handle
    = Off
    | Unlisted String
    | Picked { place : Int, device : { id : String, label : String }, stream : Stream handle }


type Stream handle
    = Closed
    | Opening
    | Open handle
    | Failed String


{-| A shader that fails to compile leaves the last good one `rendered` and makes the
`draft` `Invalid`.
-}
type Gpu
    = Acquiring
    | Unavailable String
    | Acquired { handle : Interop.Gpu, rendered : Maybe Rendered, draft : Draft }


type alias Rendered =
    { code : String
    , pipeline : Interop.Pipeline
    , uniforms : List Uniform.Uniform
    , bindings : List Uniform.Binding
    }


{-| A `Lapsed` folder was remembered and waits to be allowed again, a `Listing` one was asked for.
-}
type Folder
    = Shut
    | Barred String
    | Lapsed Remembered
    | Listing Remembered
    | Mounted { handle : Interop.Folder, name : String, files : List String }


type alias Remembered =
    { handle : Interop.Folder, name : String }


{-| Edits go to the draft while the file is `Unpicked` or `Dormant`, and to the `Synced` or
`Unsynced` one. A `Dormant` file was remembered and waits to be allowed again.
-}
type File
    = Unpicked
    | Dormant String
    | Synced Attached
    | Unsynced Attached String


type Pick
    = Unasked
    | Loading String
    | Unread { name : String, error : String }


type alias Attached =
    { handle : Interop.File, name : String }


type Draft
    = Checking
    | Rendering
    | Valid Interop.Pipeline
    | Invalid { error : String, faults : List Interop.Fault }


type Route
    = Editor (Maybe String)
    | Phone (Maybe String)


route : Url.Url -> Route
route url =
    let
        code =
            Parser.custom "CODE"
                (\segment ->
                    if String.length segment == 4 && String.all Char.isDigit segment then
                        Just segment

                    else
                        Nothing
                )
    in
    Maybe.withDefault (Editor Nothing)
        (Parser.parse
            (Parser.oneOf
                [ Parser.map (Editor Nothing) Parser.top
                , Parser.map (Just >> Editor) code
                , Parser.map (Phone Nothing) (Parser.s "r")
                , Parser.map (Just >> Phone) (Parser.s "r" </> code)
                ]
            )
            url
        )


init : Decode.Value -> Url.Url -> Maybe Navigation.Key -> ( Model, Cmd Msg )
init flags url key =
    let
        saved =
            Result.withDefault { platform = Interop.Other } (InteropPorts.decodeFlags flags)

        ( page, link, cmd ) =
            case route url of
                Editor code ->
                    ( Studio
                    , Maybe.withDefault Unlinked (Maybe.map Hosting code)
                    , Cmd.batch
                        [ InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.draft })
                        , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.settings })
                        , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.session })
                        , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.hud })
                        , InteropPorts.fromElm Interop.RecallFolder
                        , InteropPorts.fromElm Interop.RecallFile
                        , Task.perform (\{ viewport } -> Resized (round viewport.width) (round viewport.height)) Browser.Dom.getViewport
                        , Maybe.withDefault Cmd.none (Maybe.map host code)
                        ]
                    )

                Phone code ->
                    Remote.init code
                        |> (\( remote, joining ) -> ( Controller remote, Unlinked, Cmd.map RemoteMsg joining ))
    in
    ( { code = shader
      , good = shader
      , caret = 0
      , cursors = Single
      , history = []
      , editor = Shown
      , hud = 90
      , help = Dismissed
      , viewport = Nothing
      , time = 0
      , mouse = { x = 0, y = 0 }
      , cam = Off
      , mic = Off
      , tab = Closed
      , tap = { times = [], bpm = 128, beat = 0 }
      , switches = Set.empty
      , page = page
      , link = link
      , key = key
      , visibility = Browser.Events.Visible
      , pads = Dict.empty
      , sliders = Dict.empty
      , trap = Trapped
      , platform = saved.platform
      , gpu = Acquiring
      , folder = Shut
      , file = Unpicked
      , pick = Unasked
      , openai = SignedOut
      , preference = { model = Nothing, effort = Nothing, speed = Codex.Standard }
      }
    , cmd
    )


visit : Model -> String -> Cmd Msg
visit model path =
    Maybe.withDefault Cmd.none (Maybe.map (\key -> Navigation.replaceUrl key path) model.key)


host : String -> Cmd Msg
host code =
    InteropPorts.fromElm (Interop.AcquireRemote { code = code, role = Interop.Host })


keys : { settings : String, session : String, draft : String, good : String, hud : String }
keys =
    { settings = "openai.settings", session = "openai.session", draft = "editor.draft", good = "editor.good", hud = "editor.hud" }


save : String -> String -> Cmd Msg
save key code =
    InteropPorts.fromElm
        (Interop.WriteLocalStorage
            { key = key
            , value =
                if code == shader then
                    Nothing

                else
                    Just code
            }
        )


write : File -> String -> Cmd Msg
write file code =
    case file of
        Unpicked ->
            save keys.draft code

        Dormant _ ->
            save keys.draft code

        Synced { handle, name } ->
            InteropPorts.fromElm (Interop.WriteFile { file = handle, name = name, text = code })

        Unsynced { handle, name } _ ->
            InteropPorts.fromElm (Interop.WriteFile { file = handle, name = name, text = code })


attached : File -> Maybe Attached
attached file =
    case file of
        Synced found ->
            Just found

        Unsynced found _ ->
            Just found

        Unpicked ->
            Nothing

        Dormant _ ->
            Nothing


named : File -> Maybe String
named file =
    case file of
        Unpicked ->
            Nothing

        Dormant name ->
            Just name

        Synced { name } ->
            Just name

        Unsynced { name } _ ->
            Just name


remembered : Folder -> Maybe Remembered
remembered folder =
    case folder of
        Lapsed lapsed ->
            Just lapsed

        Listing listing ->
            Just listing

        Shut ->
            Nothing

        Barred _ ->
            Nothing

        Mounted _ ->
            Nothing


sifted : String -> List String -> List String
sifted query files =
    let
        needle =
            String.toLower query

        ( close, loose ) =
            List.partition (String.toLower >> String.contains needle)
                (List.filter (String.toLower >> String.toList >> scattered (String.toList needle)) files)
    in
    close ++ loose


scattered : List Char -> List Char -> Bool
scattered needle hay =
    case ( needle, hay ) of
        ( [], _ ) ->
            True

        ( _, [] ) ->
            False

        ( wanted :: rest, letter :: after ) ->
            if wanted == letter then
                scattered rest after

            else
                scattered needle after


unsaved : Folder -> File -> Pick -> Maybe String
unsaved folder file pick =
    List.head
        (List.filterMap identity
            [ case pick of
                Unread { name, error } ->
                    Just (name ++ ": " ++ error)

                Unasked ->
                    Nothing

                Loading _ ->
                    Nothing
            , case file of
                Unsynced { name } error ->
                    Just (name ++ ": " ++ error)

                Unpicked ->
                    Nothing

                Dormant _ ->
                    Nothing

                Synced _ ->
                    Nothing
            , case folder of
                Barred error ->
                    Just ("Folder: " ++ error)

                Shut ->
                    Nothing

                Lapsed _ ->
                    Nothing

                Listing _ ->
                    Nothing

                Mounted _ ->
                    Nothing
            ]
        )


shader : String
shader =
    """// A glass prism over a halftone of your camera. It follows the mouse, and the
// microphone drives its size, its glow and the discs behind it. The glow also
// flashes on the beat you tap, and the colors change every four beats.
// A phone remote moves and turns the prism with two fingers on its pad, and
// its sliders set the dots, the color split, the glow and the hue.

// The comment after each field or binding says what feeds it.
struct Uniforms {
    resolution: vec2f, // @resolution
    time: f32,         // @time
    mouse: vec2f,      // @mouse
    volume: f32,       // @mic.volume
    bands: vec3f,      // @mic.bands
    beat: f32,         // @beat
    bpm: f32,          // @bpm
    mirrorX: f32,      // @toggle.1
    mirrorY: f32,      // @toggle.2
    grain: f32,        // @slider.0
    split: f32,        // @slider.1
    glare: f32,        // @slider.2
    hue: f32,          // @slider.3
    nudge: vec2f,      // @pad.0
    spin: vec2f,       // @pad.1
}

@group(0) @binding(0) var<uniform> u: Uniforms;
@group(0) @binding(1) var cam: texture_external; // @cam.frame
@group(0) @binding(2) var bilinear: sampler;     // @sampler

// How far a finger is from the pad's center, with y going down like the screen.
fn pad(touch: vec2f) -> vec2f {
    return vec2f(touch.x - 0.5, 0.5 - touch.y);
}

// Start at the screen center until the mouse moves. The first finger on the
// pad moves it further.
fn prismCenter() -> vec2f {
    let pointer = select(u.mouse, 0.5 * u.resolution, all(u.mouse == vec2f(0)));
    return pointer + pad(u.nudge) * u.resolution;
}

// The flat values are the same for every pixel, so the vertex shader
// computes them once.
struct VertexOutput {
    @builtin(position) position: vec4f,
    @location(0) @interpolate(flat) pastel: vec3f,
    @location(1) @interpolate(flat) rotation: vec4f,
    @location(2) @interpolate(flat) depthScale: f32,
    @location(3) @interpolate(flat) center: vec2f,
}

// One triangle, larger than the screen, covers every pixel.
@vertex
fn vertex(@builtin(vertex_index) i: u32) -> VertexOutput {
    let corner = vec2f(f32((i << 1) & 2), f32(i & 2));
    // A new random pastel every four beats, shifted by slider 3.
    let interval = floor(u.time * u.bpm / 240.0);
    let hue = fract(sin(interval * 127.1 + 311.7) * 43758.5453) + u.hue;
    let pastel = 0.8 + 0.2 * cos(hue * 6.283185 + vec3f(0, 2.0944, 4.1888));
    // Face the viewer at the center, then turn with the mouse and with the
    // second finger on the pad.
    let pointer = prismCenter() / u.resolution - 0.5 + pad(u.spin);
    let angle = pointer * vec2f(6.283185, 3.141593);
    let rotation = vec4f(sin(angle), cos(angle));
    // Bass brings the prism closer, and it moves back as the bass fades.
    let bass = smoothstep(0.02, 0.85, u.bands.x);
    // Keep the whole triangle visible at the initial position.
    let fit = max(0.94, 1.08 * u.resolution.y / u.resolution.x);
    let depthScale = max(mix(1.18, 0.68, bass), fit);
    // The triangle extends one radius above its origin and half below.
    // Shift its origin down so its visible bounds are centered.
    let axis = vec2f(rotation.x * rotation.y, rotation.w);
    let center = prismCenter() + axis * (0.14 * u.resolution.y / depthScale);
    return VertexOutput(vec4f(corner * 2 - 1, 0, 1), pastel, rotation, depthScale, center);
}

// A point on a circle around the origin.
fn orbit(angle: f32, radius: f32) -> vec2f {
    return radius * vec2f(cos(angle), sin(angle));
}

// 1 inside a disc that grows with the level, 0 outside.
fn circle(point: vec2f, center: vec2f, level: f32) -> f32 {
    return step(length(point - center), 0.15 + 0.3 * level);
}

// The camera, mirrored and cropped to fill the screen. Toggle 1 mirrors it
// back horizontally and toggle 2 mirrors it vertically.
fn cameraColor(pixel: vec2f) -> vec3f {
    let size = vec2f(textureDimensions(cam));
    let scale = max(u.resolution.x / size.x, u.resolution.y / size.y);
    let uv = (pixel - 0.5 * u.resolution) / (size * scale) + 0.5;
    let mirrored = abs(vec2f(u.mirrorX, u.mirrorY) - vec2f(1 - uv.x, uv.y));
    return textureSampleBaseClampToEdge(cam, bilinear, mirrored).rgb;
}

// Brightness of the inverted camera, so dark areas are close to 1.
fn brightness(pixel: vec2f) -> f32 {
    let color = 1 - cameraColor(pixel);
    return dot(color, vec3f(0.299, 0.587, 0.114));
}

// What is behind the glass: the camera as halftone dots, and three discs
// orbiting the mouse, one for each band of the sound.
fn scene(pixel: vec2f, pastel: vec3f) -> vec3f {
    // The dark parts of the camera stand out as the person.
    let person = smoothstep(0.35, 0.45, brightness(pixel));
    let point = (pixel - prismCenter()) / u.resolution.y;
    // The louder the sound, the wider the orbit.
    let spread = 0.405 + 2.25 * u.volume;
    let c = circle(point, orbit(u.time, spread), u.bands.x);
    let m = circle(point, orbit(u.time + 2.0944, spread), u.bands.y);
    let y = circle(point, orbit(u.time + 4.1888, spread), u.bands.z);

    // Each disc has its own tint, and they multiply where they overlap.
    let ink = mix(vec3f(1), pastel, c) * mix(vec3f(1), pastel.yzx, m) * mix(vec3f(1), pastel.zxy, y);
    let paper = max(person, max(c, max(m, y)));
    // One dot for every 12 pixel cell, sized by the camera at its center.
    // Slider 0 grows the cells up to 48 pixels.
    let size = mix(12.0, 48.0, u.grain);
    let cell = floor(pixel / size) * size + 0.5 * size;
    let dots = person * step(length(pixel - cell), 0.5 * size * sqrt(abs(paper - brightness(cell))));
    // Subtract the dots from the paper.
    return ink * abs(paper - dots);
}

@fragment
fn fragment(input: VertexOutput) -> @location(0) vec4f {
    let position = input.position;
    let pastel = input.pastel;
    // Center the triangular face on the screen or the mouse.
    let point = (position.xy - input.center) * input.depthScale / u.resolution.y;
    let radius = 0.56;
    // Too far away to touch the prism or its glow.
    if (dot(point, point) > 0.81) {
        return vec4f(scene(position.xy, pastel), 1);
    }

    // Rotate the triangular cross section and its extrusion in 3D.
    let s = input.rotation.xy;
    let c = input.rotation.zw;
    let x = vec3f(c.x, 0, -s.x);
    let y = vec3f(s.x * s.y, c.y, c.x * s.y);
    let z = vec3f(s.x * c.y, -s.y, c.x * c.y);
    // Each face is its normal and its distance to the center: three sides of
    // the triangle and the two ends.
    let planes = array<vec4f, 5>(
        vec4f(y, 0.5 * radius),
        vec4f(0.8660254 * x - 0.5 * y, 0.5 * radius),
        vec4f(-0.8660254 * x - 0.5 * y, 0.5 * radius),
        vec4f(z, 0.62 * radius),
        vec4f(-z, 0.62 * radius)
    );

    // Clip the view ray against the five faces. It enters the glass at the
    // last face it meets from outside, and leaves at the first from inside.
    var front = -1e6;
    var back = 1e6;
    var normal = vec3f(0, 0, -1);
    var rear = vec3f(0, 0, 1);
    for (var i = 0; i < 5; i++) {
        let face = planes[i];
        let dz = select(max(face.z, 0.00001), min(face.z, -0.00001), face.z < 0);
        let depth = (face.w - dot(face.xy, point)) / dz;
        if (dz < 0) {
            if (depth > front) {
                front = depth;
                normal = face.xyz;
            }
        } else if (depth < back) {
            back = depth;
            rear = face.xyz;
        }
    }

    // Rays that miss the prism get a halo that fades with the distance to it.
    let slope = length(normal.xy * rear.z - rear.xy * normal.z);
    let gap = (front - back) * max(abs(normal.z * rear.z), 0.00001) / max(slope, 0.0001);
    // The glow flashes on every beat and fades until the next. Slider 2 makes
    // it up to four times stronger.
    let glow = pastel.zxy * (1 + 3 * u.glare) * (0.65 + 0.55 * u.volume + 0.6 * exp(-4 * u.beat));
    if (front >= back) {
        let halo = 0.32 * exp(-22 * gap) + 0.7 * exp(-125 * gap);
        return vec4f(scene(position.xy, pastel) + glow * halo, 1);
    }

    // Bend the ray as it enters the glass, then follow it to the face where
    // it leaves. 1.52 is the refractive index of glass.
    let incident = vec3f(0, 0, 1);
    let entry = vec3f(point, front);
    let inside = refract(incident, normal, 1.0 / 1.52);
    var travel = 2.0;
    var exitNormal = rear;
    var edge = 1.0;
    for (var i = 0; i < 5; i++) {
        let face = planes[i];
        let distance = max(face.w - dot(face.xyz, entry), 0.0);
        let direction = dot(face.xyz, inside);
        if (direction > 0.0001) {
            let t = distance / direction;
            if (t < travel) {
                travel = t;
                exitNormal = face.xyz;
            }
        }
        // Distance to the closest edge of the entry face, for the bevels.
        if (dot(face.xyz, normal) < 0.999) {
            edge = min(edge, distance);
        }
    }

    // Bend it again on the way out, or reflect it when it cannot leave.
    let transmitted = refract(inside, -exitNormal, 1.52);
    let internal = dot(transmitted, transmitted) < 0.01;
    let outgoing = select(transmitted, reflect(inside, exitNormal), internal);
    let offset = (inside.xy * travel + outgoing.xy * 0.16) / input.depthScale;
    let pixel = position.xy + offset * u.resolution.y;
    // Red, green and blue bend by different amounts, which splits the colors.
    // Slider 1 splits them up to seven times further.
    let dispersion = offset * (0.018 * (1 + 6 * u.split) * u.resolution.y);
    let glass = vec3f(scene(pixel - dispersion, pastel).r, scene(pixel, pastel).g, scene(pixel + dispersion, pastel).b);

    // Glass reflects more at grazing angles.
    let reflected = reflect(incident, normal);
    let fresnel = 0.04 + 0.96 * pow(1.0 - abs(normal.z), 5.0);
    // A soft studio light from the top left.
    let light = normalize(vec3f(-0.55, -0.7, -0.8));
    let shine = pow(max(dot(reflected, light), 0.0), 24.0);
    // Edges glow, and thicker glass has a deeper tint.
    let rim = exp(-180 * edge) + 0.36 * exp(-32 * edge);
    let tint = exp(-travel * (1.0 - pastel.zxy) * 0.6);
    let reflection = pastel.zxy * (0.5 - 0.35 * reflected.y);
    var color = mix(glass * tint, reflection, fresnel);
    color += glow * (rim + 0.07 + select(0.0, 0.16, internal));
    color += vec3f(1.0, 0.96, 0.88) * shine * 0.85;
    return vec4f(color, 1);
}
"""


type Action handle
    = Keep
    | Acquire String
    | Release handle


sync : Bool -> Input handle -> ( Input handle, Action handle )
sync used input =
    case ( used, input ) of
        ( False, Picked picked ) ->
            ( Picked { picked | stream = Closed }, drop picked.stream )

        ( False, Unlisted _ ) ->
            ( Off, Keep )

        ( True, Picked picked ) ->
            case picked.stream of
                Closed ->
                    ( Picked { picked | stream = Opening }, Acquire picked.device.id )

                Failed _ ->
                    ( Picked { picked | stream = Opening }, Acquire picked.device.id )

                Opening ->
                    ( input, Keep )

                Open _ ->
                    ( input, Keep )

        ( False, Off ) ->
            ( input, Keep )

        ( True, Off ) ->
            ( input, Keep )

        ( True, Unlisted _ ) ->
            ( input, Keep )


drop : Stream handle -> Action handle
drop flow =
    case flow of
        Open handle ->
            Release handle

        Closed ->
            Keep

        Opening ->
            Keep

        Failed _ ->
            Keep


listed : Interop.Order -> List { id : String, label : String } -> Input handle -> ( Input handle, Action handle )
listed order devices input =
    case input of
        Picked picked ->
            ( turn order (Just picked.device.id) devices, drop picked.stream )

        Off ->
            ( turn order Nothing devices, Keep )

        Unlisted _ ->
            ( turn order Nothing devices, Keep )


turn : Interop.Order -> Maybe String -> List { id : String, label : String } -> Input handle
turn order current devices =
    case order of
        Interop.Next ->
            next current 1 devices

        Interop.Previous ->
            case next current 1 (List.reverse devices) of
                Picked picked ->
                    Picked { picked | place = List.length devices + 1 - picked.place }

                Off ->
                    Off

                Unlisted error ->
                    Unlisted error


next : Maybe String -> Int -> List { id : String, label : String } -> Input handle
next current place devices =
    case ( current, devices ) of
        ( _, [] ) ->
            Off

        ( Nothing, first :: _ ) ->
            Picked { place = place, device = first, stream = Closed }

        ( Just id, first :: rest ) ->
            if first.id == id then
                next Nothing (place + 1) rest

            else
                next current (place + 1) rest


opened : String -> handle -> Input handle -> ( Input handle, Action handle )
opened device handle input =
    case input of
        Picked picked ->
            if picked.device.id /= device then
                ( input, Release handle )

            else
                case picked.stream of
                    Opening ->
                        ( Picked { picked | stream = Open handle }, Keep )

                    Closed ->
                        ( input, Release handle )

                    Open _ ->
                        ( input, Release handle )

                    Failed _ ->
                        ( input, Release handle )

        Off ->
            ( input, Release handle )

        Unlisted _ ->
            ( input, Release handle )


refused : String -> String -> Input handle -> Input handle
refused device error input =
    case input of
        Picked picked ->
            if picked.device.id /= device then
                input

            else
                case picked.stream of
                    Opening ->
                        Picked { picked | stream = Failed error }

                    Closed ->
                        input

                    Open _ ->
                        input

                    Failed _ ->
                        input

        Off ->
            input

        Unlisted _ ->
            input


lost : String -> Input handle -> ( Input handle, Action handle )
lost device input =
    case input of
        Picked picked ->
            if picked.device.id /= device then
                ( input, Keep )

            else
                case picked.stream of
                    Open handle ->
                        ( Picked { picked | stream = Failed "The device was disconnected." }, Release handle )

                    Closed ->
                        ( input, Keep )

                    Opening ->
                        ( input, Keep )

                    Failed _ ->
                        ( input, Keep )

        Off ->
            ( input, Keep )

        Unlisted _ ->
            ( input, Keep )


tapped : Float -> Tap -> Tap
tapped at { times, bpm } =
    let
        recent =
            case times of
                last :: _ ->
                    if at - last > 2000 then
                        []

                    else
                        List.take 7 times

                [] ->
                    []
    in
    { times = at :: recent
    , bpm =
        case List.head (List.reverse recent) of
            Just first ->
                60000 * toFloat (List.length recent) / (at - first)

            Nothing ->
                bpm
    , beat = 0
    }


nudged : Int -> Tap -> Tap
nudged step tap =
    { times = [], bpm = toFloat (clamp 30 300 (round tap.bpm + step)), beat = tap.beat }


stream : Input handle -> Stream handle
stream input =
    case input of
        Off ->
            Closed

        Unlisted error ->
            Failed error

        Picked picked ->
            picked.stream


launch : { handle : Interop.Gpu, rendered : Maybe Rendered, draft : Draft } -> String -> Interop.Pipeline -> Model -> ( Model, Cmd Msg )
launch acquired code pipeline model =
    let
        ( settled, cmd ) =
            settle { model | good = code, gpu = Acquired { acquired | rendered = Just (render code pipeline) } }
    in
    ( settled, Cmd.batch [ cmd, save keys.good code ] )


settle : Model -> ( Model, Cmd Msg )
settle model =
    let
        used =
            usage model.gpu

        ( cam, camAction ) =
            sync used.cam model.cam

        ( mic, micAction ) =
            sync used.mic model.mic

        ( tab, tabCmd ) =
            case ( used.tab, model.tab ) of
                ( False, Open { handle } ) ->
                    ( Closed, InteropPorts.fromElm (Interop.ReleaseTab { tab = handle }) )

                ( False, Closed ) ->
                    ( Closed, Cmd.none )

                ( False, Opening ) ->
                    ( Closed, Cmd.none )

                ( False, Failed _ ) ->
                    ( Closed, Cmd.none )

                ( True, _ ) ->
                    ( model.tab, Cmd.none )
    in
    ( { model | cam = cam, mic = mic, tab = tab }, Cmd.batch [ camCmd camAction, micCmd micAction, tabCmd ] )


usage : Gpu -> { cam : Bool, mic : Bool, tab : Bool, sound : Bool, remote : Bool }
usage gpu =
    case gpu of
        Acquired { rendered } ->
            case rendered of
                Just { uniforms, bindings } ->
                    let
                        sound =
                            List.any (\{ source } -> source == Uniform.Feed Uniform.TabVolume || source == Uniform.Feed Uniform.TabBands) uniforms
                                || List.any (\{ resource } -> resource == Uniform.TabSpectrum) bindings
                    in
                    { cam = List.any (\{ resource } -> resource == Uniform.CamFrame) bindings
                    , mic =
                        List.any (\{ source } -> source == Uniform.Feed Uniform.MicVolume || source == Uniform.Feed Uniform.MicBands) uniforms
                            || List.any (\{ resource } -> resource == Uniform.MicSpectrum) bindings
                    , tab = sound || List.any (\{ resource } -> resource == Uniform.TabFrame) bindings
                    , sound = sound
                    , remote = List.any (\{ resource } -> resource == Uniform.RemoteFrame) bindings
                    }

                Nothing ->
                    { cam = False, mic = False, tab = False, sound = False, remote = False }

        Acquiring ->
            { cam = False, mic = False, tab = False, sound = False, remote = False }

        Unavailable _ ->
            { cam = False, mic = False, tab = False, sound = False, remote = False }


camCmd : Action Interop.Cam -> Cmd Msg
camCmd action =
    case action of
        Keep ->
            Cmd.none

        Acquire device ->
            InteropPorts.fromElm (Interop.AcquireCam { device = device })

        Release cam ->
            InteropPorts.fromElm (Interop.ReleaseCam { cam = cam })


micCmd : Action Interop.Mic -> Cmd Msg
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


compile : Interop.Gpu -> String -> Cmd Msg
compile gpu code =
    let
        slots =
            List.foldr
                (\{ binding, resource } found ->
                    case resource of
                        Uniform.CamFrame ->
                            { found | cams = binding :: found.cams }

                        Uniform.TabFrame ->
                            { found | cams = binding :: found.cams }

                        Uniform.RemoteFrame ->
                            { found | cams = binding :: found.cams }

                        Uniform.MicSpectrum ->
                            { found | spectra = binding :: found.spectra }

                        Uniform.TabSpectrum ->
                            { found | spectra = binding :: found.spectra }

                        Uniform.Sampler ->
                            { found | samplers = binding :: found.samplers }
                )
                { cams = [], spectra = [], samplers = [] }
                (Uniform.bindings code)
    in
    InteropPorts.fromElm (Interop.CompileShader { gpu = gpu, code = code, cams = slots.cams, spectra = slots.spectra, samplers = slots.samplers })


render : String -> Interop.Pipeline -> Rendered
render code pipeline =
    { code = code, pipeline = pipeline, uniforms = Uniform.parse code, bindings = Uniform.bindings code }


controls : Gpu -> Remote.Used
controls gpu =
    List.foldl
        (\{ source } used ->
            case source of
                Uniform.Control (Uniform.Switch number) ->
                    { used | switches = Set.insert number used.switches }

                Uniform.Control (Uniform.Slider number) ->
                    { used | sliders = Set.insert number used.sliders }

                Uniform.Control (Uniform.Pad finger) ->
                    { used | pads = Set.insert finger used.pads }

                Uniform.Feed _ ->
                    used
        )
        { switches = Set.empty, sliders = Set.empty, pads = Set.empty }
        (case gpu of
            Acquired { rendered } ->
                Maybe.withDefault [] (Maybe.map .uniforms rendered)

            Acquiring ->
                []

            Unavailable _ ->
                []
        )


bind : Model -> List Uniform.Binding -> Maybe { cams : List { binding : Int, cam : Interop.Cam }, tabs : List { binding : Int, tab : Interop.Tab }, peers : List { binding : Int, peer : Interop.Peer }, spectra : List { binding : Int, audio : Interop.Mic }, samplers : List Int }
bind model =
    List.foldr
        (\{ binding, resource } ->
            Maybe.andThen
                (\bound ->
                    case resource of
                        Uniform.CamFrame ->
                            Maybe.map (\cam -> { bound | cams = { binding = binding, cam = cam } :: bound.cams }) (open (stream model.cam))

                        Uniform.TabFrame ->
                            Maybe.map (\tab -> { bound | tabs = { binding = binding, tab = tab.handle } :: bound.tabs }) (open model.tab)

                        Uniform.RemoteFrame ->
                            case model.link of
                                Linked peer Filmed ->
                                    Just { bound | peers = { binding = binding, peer = peer } :: bound.peers }

                                Linked _ Blank ->
                                    Nothing

                                Unlinked ->
                                    Nothing

                                Hosting _ ->
                                    Nothing

                                Paused _ ->
                                    Nothing

                        Uniform.MicSpectrum ->
                            Maybe.map (\mic -> { bound | spectra = { binding = binding, audio = mic } :: bound.spectra }) (open (stream model.mic))

                        Uniform.TabSpectrum ->
                            Maybe.map (\tab -> { bound | spectra = { binding = binding, audio = Interop.sound tab.handle } :: bound.spectra }) (open model.tab)

                        Uniform.Sampler ->
                            Just { bound | samplers = binding :: bound.samplers }
                )
        )
        (Just { cams = [], tabs = [], peers = [], spectra = [], samplers = [] })



-- UPDATE


type Msg
    = Resized Int Int
    | CodeChanged String
    | Unwound String
    | Typed { value : String, start : Int, end : Int, input : Cursor.Input }
    | CaretMoved
    | SelectionChanged Int
    | OccurrencePressed { value : String, start : Int, end : Int }
    | SearchPressed { value : String, start : Int, end : Int }
    | MatchPressed Interop.Order
    | Revealed
    | RenderPressed
    | TabPressed Indent.Edit
    | CommentPressed Indent.Edit
    | AskPressed { prompt : Maybe String, code : String }
    | CancelPressed
    | GotPatches (Result String (List Assist.Patch))
    | PatchesPlaced
    | Ticked Float
    | MouseMoved Float Float
    | CamPressed Interop.Order
    | MicPressed Interop.Order
    | SharePressed
    | Tapped Float
    | Nudged Int
    | Faded Int
    | Switched Int
    | TrapReleased
    | EditorBlurred
    | KeyRepeated
    | HidePressed
    | NewPressed
    | SavePressed
    | SaveAsPressed
    | ReopenPressed
    | RevertPressed
    | ResetPressed
    | ResetReady { code : String, caret : Int }
    | EditorFocused
    | HelpPressed
    | HelpDismissed
    | OpenAiPressed
    | SignInMsg Progress
    | Restored String Time.Posix
    | ModelPicked Codex.Model
    | EffortPicked String
    | FastPressed
    | LogoutPressed
    | FolderPressed
    | FilesPressed
    | FinderTyped String
    | FinderMoved Int
    | FinderEntered
    | FilePicked String
    | FileShown
    | RemotePressed
    | Dialed Time.Posix
    | Redialed String
    | VisibilityChanged Browser.Events.Visibility
    | LinkClicked Browser.UrlRequest
    | UrlChanged
    | RemoteMsg Remote.Msg
    | GotInterop (Result Decode.Error Interop.ToElm)


type Progress
    = CodePressed
    | GotCode (Result String Codex.Code)
    | PollDue
    | Polled (Result String (Maybe Codex.Grant))
    | GotSession (Result String Codex.Session)
    | GotModels (Result String (List Codex.Model))


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( model.page, msg ) of
        ( Controller remote, RemoteMsg sent ) ->
            Tuple.mapBoth (\moved -> { model | page = Controller moved }) (Cmd.map RemoteMsg) (Remote.update model.key sent remote)

        ( Controller remote, GotInterop (Ok (Interop.Remote event)) ) ->
            Tuple.mapBoth (\moved -> { model | page = Controller moved }) (Cmd.map RemoteMsg) (Remote.update model.key (Remote.GotInterop event) remote)

        ( Controller _, _ ) ->
            ( model, Cmd.none )

        ( Studio, _ ) ->
            let
                ( moved, cmd ) =
                    react msg model
            in
            case moved.link of
                Linked peer _ ->
                    if moved.tap.bpm /= model.tap.bpm || moved.switches /= model.switches || controls moved.gpu /= controls model.gpu then
                        ( moved, Cmd.batch [ cmd, mirror peer moved ] )

                    else
                        ( moved, cmd )

                Unlinked ->
                    ( moved, cmd )

                Hosting _ ->
                    ( moved, cmd )

                Paused _ ->
                    ( moved, cmd )


mirror : Interop.Peer -> Model -> Cmd Msg
mirror peer model =
    InteropPorts.fromElm (Interop.SendRemote { peer = peer, text = Remote.echo { bpm = model.tap.bpm, switches = model.switches, used = controls model.gpu } })


react : Msg -> Model -> ( Model, Cmd Msg )
react msg model =
    case msg of
        Resized width height ->
            ( { model | viewport = Just { width = width, height = height } }, Cmd.none )

        CodeChanged code ->
            if code == model.code then
                ( model, Cmd.none )

            else
                Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, write model.file code ]) (recode code model)

        Unwound code ->
            let
                ( changed, cmd ) =
                    react (CodeChanged code) model
            in
            case List.head (List.filter (\marks -> marks.code == code) model.history) of
                Just marks ->
                    if model.cursors == Multiple marks then
                        ( changed, cmd )

                    else
                        ( { changed | cursors = Multiple marks }, Cmd.batch [ cmd, select marks.primary ] )

                Nothing ->
                    ( changed, cmd )

        Typed { value, start, end, input } ->
            let
                others =
                    beside value { start = start, end = end } model.cursors

                edit =
                    Cursor.edit input value { start = start, end = end } others
            in
            ( if List.isEmpty others then
                model

              else
                let
                    marks =
                        { code = edit.code, primary = edit.primary, others = edit.others }
                in
                { model | cursors = Multiple marks, history = List.take 100 (marks :: model.history) }
            , InteropPorts.fromElm (Interop.ReplaceText { id = "editor", from = edit.from, to = edit.to, text = edit.text, start = edit.primary.start, end = edit.primary.end })
            )

        CaretMoved ->
            ( { model | cursors = Single, trap = Trapped }, Cmd.none )

        SelectionChanged caret ->
            ( { model | caret = caret }, Cmd.none )

        OccurrencePressed { value, start, end } ->
            let
                others =
                    beside value { start = start, end = end } model.cursors
            in
            if start /= end then
                case Cursor.next value { start = start, end = end } others of
                    Just found ->
                        let
                            marks =
                                { code = value, primary = found, others = { start = start, end = end } :: others }
                        in
                        ( { model | cursors = Multiple marks, history = List.take 100 (marks :: model.history) }
                        , Cmd.batch [ select found, reveal "cursor" ]
                        )

                    Nothing ->
                        ( model, Cmd.none )

            else
                case ( others, Cursor.word start value ) of
                    ( [], Just found ) ->
                        ( { model | cursors = Single }, select found )

                    ( [], Nothing ) ->
                        ( model, Cmd.none )

                    ( _ :: _, _ ) ->
                        ( model, Cmd.none )

        SearchPressed { value, start } ->
            case Cursor.word start value of
                Just found ->
                    ( { model | cursors = Seeking found }, select found )

                Nothing ->
                    ( model, Cmd.none )

        MatchPressed order ->
            case model.cursors of
                Seeking current ->
                    let
                        matches =
                            Cursor.same model.code current
                    in
                    case
                        List.head
                            (case order of
                                Interop.Next ->
                                    List.filter (\{ start } -> start > current.start) matches ++ matches

                                Interop.Previous ->
                                    List.reverse (matches ++ List.filter (\{ start } -> start < current.start) matches)
                            )
                    of
                        Just found ->
                            ( { model | cursors = Seeking found }
                            , Cmd.batch [ select found, reveal ("line-" ++ String.fromInt (Cursor.position found.start model.code).line) ]
                            )

                        Nothing ->
                            ( model, Cmd.none )

                Single ->
                    ( model, Cmd.none )

                Multiple _ ->
                    ( model, Cmd.none )

        Revealed ->
            ( model, Cmd.none )

        TabPressed { from, to, text, start, end } ->
            ( model, InteropPorts.fromElm (Interop.ReplaceText { id = "editor", from = from, to = to, text = text, start = start, end = end }) )

        CommentPressed edit ->
            react (TabPressed edit) model

        CancelPressed ->
            case assist model.openai of
                Asking _ ->
                    ( assisted Resting model, Http.cancel "openai" )

                Capturing _ ->
                    ( assisted Resting model, Cmd.none )

                Resting ->
                    ( model, Cmd.none )

                Proposed _ ->
                    ( model, Cmd.none )

                Declined _ ->
                    ( model, Cmd.none )

        AskPressed asked ->
            let
                unsigned =
                    case asked.prompt of
                        Just _ ->
                            ( { model | openai = Refused "Sign in to Open AI first." }, Cmd.none )

                        Nothing ->
                            ( model, Cmd.none )
            in
            case model.openai of
                SignedIn chosen ->
                    let
                        answer =
                            case asked.prompt of
                                Just prompt ->
                                    case ( chosen.model.vision, model.gpu ) of
                                        ( Codex.Sighted, Acquired _ ) ->
                                            ( assisted (Capturing { prompt = prompt, code = asked.code }) model, Cmd.none )

                                        ( Codex.Sighted, Acquiring ) ->
                                            question chosen { prompt = prompt, code = asked.code } Nothing model

                                        ( Codex.Sighted, Unavailable _ ) ->
                                            question chosen { prompt = prompt, code = asked.code } Nothing model

                                        ( Codex.Blind, _ ) ->
                                            question chosen { prompt = prompt, code = asked.code } Nothing model

                                Nothing ->
                                    ( model, Cmd.none )
                    in
                    case chosen.assist of
                        Asking _ ->
                            update CancelPressed model

                        Capturing _ ->
                            update CancelPressed model

                        Resting ->
                            answer

                        Proposed _ ->
                            answer

                        Declined _ ->
                            answer

                SignedOut ->
                    unsigned

                Refused _ ->
                    unsigned

                SigningIn _ ->
                    ( model, Cmd.none )

        GotPatches result ->
            case assist model.openai of
                Asking base ->
                    case Result.andThen (\patches -> Assist.plan patches base) result of
                        Ok plan ->
                            ( assisted (Proposed { base = base, plan = plan }) { model | editor = Shown }
                            , Task.attempt (\_ -> PatchesPlaced) (Browser.Dom.focus "editor")
                            )

                        Err error ->
                            ( assisted (Declined error) model, Cmd.none )

                Resting ->
                    ( model, Cmd.none )

                Capturing _ ->
                    ( model, Cmd.none )

                Proposed _ ->
                    ( model, Cmd.none )

                Declined _ ->
                    ( model, Cmd.none )

        PatchesPlaced ->
            case assist model.openai of
                Proposed { base, plan } ->
                    if base == model.code then
                        ( model, InteropPorts.fromElm (Interop.ReplaceText { id = "editor", from = plan.from, to = plan.to, text = plan.text, start = plan.from, end = plan.from }) )

                    else
                        ( assisted (Declined "The code changed since asking.") model, Cmd.none )

                Resting ->
                    ( model, Cmd.none )

                Capturing _ ->
                    ( model, Cmd.none )

                Asking _ ->
                    ( model, Cmd.none )

                Declined _ ->
                    ( model, Cmd.none )

        RenderPressed ->
            case ( model.gpu, applicable model ) of
                ( Acquired acquired, True ) ->
                    case acquired.draft of
                        Valid pipeline ->
                            launch acquired model.code pipeline model

                        Checking ->
                            ( { model | gpu = Acquired { acquired | draft = Rendering } }, Cmd.none )

                        Rendering ->
                            ( model, Cmd.none )

                        Invalid _ ->
                            ( model, Cmd.none )

                ( Acquired _, False ) ->
                    ( model, Cmd.none )

                ( Acquiring, _ ) ->
                    ( model, Cmd.none )

                ( Unavailable _, _ ) ->
                    ( model, Cmd.none )

        Ticked delta ->
            let
                time =
                    model.time + delta / 1000

                turned =
                    model.tap.beat + delta * model.tap.bpm / 60000

                tap =
                    model.tap

                beat =
                    turned - toFloat (floor turned)

                ticked =
                    { model | time = time, tap = { tap | beat = beat } }
            in
            case ( model.gpu, model.viewport ) of
                ( Acquired { handle, rendered }, Just viewport ) ->
                    case Maybe.andThen (\shown -> Maybe.map (Tuple.pair shown) (bind model shown.bindings)) rendered of
                        Just ( { pipeline, uniforms }, bound ) ->
                            let
                                shared =
                                    Maybe.map (.handle >> Interop.sound) (open model.tab)
                            in
                            ( ticked
                            , InteropPorts.fromElm
                                (Interop.Draw
                                    { gpu = handle
                                    , pipeline = pipeline
                                    , uniforms =
                                        List.filterMap
                                            (\{ offset, scalar, count, source } ->
                                                Maybe.map (\values -> { offset = offset, scalar = scalar, values = List.take count values })
                                                    (case source of
                                                        Uniform.Feed Uniform.Mouse ->
                                                            Just [ model.mouse.x, model.mouse.y ]

                                                        Uniform.Feed Uniform.Resolution ->
                                                            Just [ toFloat viewport.width, toFloat viewport.height ]

                                                        Uniform.Feed Uniform.Time ->
                                                            Just [ time ]

                                                        Uniform.Feed Uniform.MicVolume ->
                                                            Nothing

                                                        Uniform.Feed Uniform.MicBands ->
                                                            Nothing

                                                        Uniform.Feed Uniform.TabVolume ->
                                                            Nothing

                                                        Uniform.Feed Uniform.TabBands ->
                                                            Nothing

                                                        Uniform.Feed Uniform.Bpm ->
                                                            Just [ model.tap.bpm ]

                                                        Uniform.Feed Uniform.Beat ->
                                                            Just [ beat ]

                                                        Uniform.Control (Uniform.Switch number) ->
                                                            Just
                                                                [ if Set.member number model.switches then
                                                                    1

                                                                  else
                                                                    0
                                                                ]

                                                        Uniform.Control (Uniform.Pad finger) ->
                                                            Just
                                                                (case Dict.get finger model.pads of
                                                                    Just { x, y, held } ->
                                                                        [ x
                                                                        , y
                                                                        , if held then
                                                                            1

                                                                          else
                                                                            0
                                                                        ]

                                                                    Nothing ->
                                                                        [ 0.5, 0.5, 0 ]
                                                                )

                                                        Uniform.Control (Uniform.Slider number) ->
                                                            Just [ Maybe.withDefault 0 (Dict.get number model.sliders) ]
                                                    )
                                            )
                                            uniforms
                                    , volumes = audio Uniform.MicVolume (open (stream model.mic)) uniforms ++ audio Uniform.TabVolume shared uniforms
                                    , bands = audio Uniform.MicBands (open (stream model.mic)) uniforms ++ audio Uniform.TabBands shared uniforms
                                    , cams = bound.cams
                                    , tabs = bound.tabs
                                    , peers = bound.peers
                                    , spectra = bound.spectra
                                    , capture =
                                        case assist model.openai of
                                            Capturing _ ->
                                                True

                                            Resting ->
                                                False

                                            Asking _ ->
                                                False

                                            Proposed _ ->
                                                False

                                            Declined _ ->
                                                False
                                    , samplers = bound.samplers
                                    }
                                )
                            )

                        Nothing ->
                            captured Nothing ticked

                ( Acquired _, Nothing ) ->
                    captured Nothing ticked

                ( Acquiring, _ ) ->
                    captured Nothing ticked

                ( Unavailable _, _ ) ->
                    captured Nothing ticked

        MouseMoved x y ->
            ( { model | mouse = { x = x, y = y } }, Cmd.none )

        CamPressed order ->
            ( model, InteropPorts.fromElm (Interop.ListDevices { kind = Interop.Cam, order = order }) )

        MicPressed order ->
            ( model, InteropPorts.fromElm (Interop.ListDevices { kind = Interop.Mic, order = order }) )

        SharePressed ->
            case ( (usage model.gpu).tab, model.tab ) of
                ( _, Open { handle } ) ->
                    ( { model | tab = Closed }, InteropPorts.fromElm (Interop.ReleaseTab { tab = handle }) )

                ( True, Closed ) ->
                    ( { model | tab = Opening }, InteropPorts.fromElm Interop.AcquireTab )

                ( True, Failed _ ) ->
                    ( { model | tab = Opening }, InteropPorts.fromElm Interop.AcquireTab )

                ( False, Closed ) ->
                    ( model, Cmd.none )

                ( False, Failed _ ) ->
                    ( model, Cmd.none )

                ( _, Opening ) ->
                    ( model, Cmd.none )

        Tapped at ->
            ( { model | tap = tapped at model.tap }, Cmd.none )

        Nudged step ->
            ( { model | tap = nudged step model.tap }, Cmd.none )

        Faded step ->
            let
                hud =
                    clamp 0 100 (model.hud + step)
            in
            ( { model | hud = hud }
            , InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.hud, value = Just (String.fromInt hud) })
            )

        Switched number ->
            ( { model
                | switches =
                    if Set.member number model.switches then
                        Set.remove number model.switches

                    else
                        Set.insert number model.switches
              }
            , Cmd.none
            )

        TrapReleased ->
            ( { model | trap = Released }, Cmd.none )

        EditorBlurred ->
            ( { model | trap = Trapped }, Cmd.none )

        KeyRepeated ->
            ( model, Cmd.none )

        NewPressed ->
            let
                ( started, cmd ) =
                    replace { code = shader, caret = 0 } { model | file = Unpicked, pick = Unasked }
            in
            ( started, Cmd.batch [ cmd, InteropPorts.fromElm Interop.ReleaseFile ] )

        SavePressed ->
            case model.file of
                Synced _ ->
                    ( model, write model.file model.code )

                Unsynced _ _ ->
                    ( model, write model.file model.code )

                Dormant _ ->
                    case model.pick of
                        Loading _ ->
                            ( model, Cmd.none )

                        Unasked ->
                            react ReopenPressed model

                        Unread _ ->
                            react ReopenPressed model

                Unpicked ->
                    case model.pick of
                        Loading _ ->
                            ( model, Cmd.none )

                        Unasked ->
                            react SaveAsPressed model

                        Unread _ ->
                            react SaveAsPressed model

        SaveAsPressed ->
            ( model
            , InteropPorts.fromElm
                (Interop.SaveFile
                    { folder =
                        case model.folder of
                            Mounted mounted ->
                                Just mounted.handle

                            Shut ->
                                Nothing

                            Barred _ ->
                                Nothing

                            Lapsed _ ->
                                Nothing

                            Listing _ ->
                                Nothing
                    , name =
                        named model.file
                            |> Maybe.andThen (String.split "/" >> List.reverse >> List.head)
                            |> Maybe.withDefault "shader.wgsl"
                    , text = model.code
                    }
                )
            )

        ReopenPressed ->
            ( model, InteropPorts.fromElm Interop.RecallFile )

        HidePressed ->
            case model.editor of
                Shown ->
                    ( { model | editor = Covered }, Cmd.none )

                Covered ->
                    ( { model | editor = Shown }, Task.attempt (\_ -> EditorFocused) (Browser.Dom.focus "editor") )

        RevertPressed ->
            replace { code = model.good, caret = min model.caret (String.length model.good) } model

        ResetPressed ->
            replace { code = shader, caret = 0 } { model | help = Dismissed }

        ResetReady { code, caret } ->
            ( model
            , Cmd.batch
                [ InteropPorts.fromElm (Interop.ReplaceText { id = "editor", from = 0, to = String.length model.code, text = code, start = caret, end = caret })
                , reveal ("line-" ++ String.fromInt (Cursor.position caret code).line)
                ]
            )

        EditorFocused ->
            ( model, Cmd.none )

        HelpPressed ->
            ( { model | help = Summoned }, Cmd.none )

        HelpDismissed ->
            ( { model | help = Dismissed }, Cmd.none )

        OpenAiPressed ->
            case model.openai of
                SignedOut ->
                    ( { model | openai = SigningIn Requesting }, ask (GotCode >> SignInMsg) Codex.askCode )

                Refused _ ->
                    ( { model | openai = SigningIn Requesting }, ask (GotCode >> SignInMsg) Codex.askCode )

                SigningIn _ ->
                    ( model, Cmd.none )

                SignedIn _ ->
                    ( model, Cmd.none )

        SignInMsg progress ->
            case model.openai of
                SigningIn step ->
                    advance progress step model

                SignedOut ->
                    ( model, Cmd.none )

                SignedIn _ ->
                    ( model, Cmd.none )

                Refused _ ->
                    ( model, Cmd.none )

        Restored stored now ->
            case ( model.openai, Codex.decode now stored ) of
                ( SignedOut, Ok session ) ->
                    ( { model | openai = SigningIn (Fetching session) }, ask (GotModels >> SignInMsg) (Codex.models session) )

                ( SignedOut, Err _ ) ->
                    ( model, Cmd.none )

                ( SigningIn _, _ ) ->
                    ( model, Cmd.none )

                ( SignedIn _, _ ) ->
                    ( model, Cmd.none )

                ( Refused _, _ ) ->
                    ( model, Cmd.none )

        ModelPicked picked ->
            choose (\chosen -> { chosen | model = picked, effort = level chosen.effort picked }) model

        EffortPicked picked ->
            choose (\chosen -> { chosen | effort = Just picked }) model

        FastPressed ->
            choose
                (\chosen ->
                    { chosen
                        | speed =
                            case chosen.speed of
                                Codex.Standard ->
                                    Codex.Fast

                                Codex.Fast ->
                                    Codex.Standard
                    }
                )
                model

        LogoutPressed ->
            ( { model | openai = SignedOut }
            , InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.session, value = Nothing })
            )

        GotInterop (Ok (Interop.AcquireGpuOk { gpu })) ->
            ( { model
                | gpu =
                    Acquired
                        { handle = gpu
                        , rendered = Nothing
                        , draft =
                            case attached model.file of
                                Just _ ->
                                    Rendering

                                Nothing ->
                                    Checking
                        }
              }
            , compile gpu model.good
            )

        GotInterop (Ok (Interop.AcquireGpuErr { error })) ->
            ( { model | gpu = Unavailable error }, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderOk { pipeline, code })) ->
            case model.gpu of
                Acquired acquired ->
                    case ( code == model.code, acquired.rendered, acquired.draft ) of
                        ( True, _, Rendering ) ->
                            launch { acquired | draft = Valid pipeline } code pipeline model

                        ( True, Nothing, _ ) ->
                            launch { acquired | draft = Valid pipeline } code pipeline model

                        ( True, Just _, _ ) ->
                            ( { model | gpu = Acquired { acquired | draft = Valid pipeline } }, Cmd.none )

                        ( False, Nothing, _ ) ->
                            if code == model.good then
                                let
                                    ( launched, cmd ) =
                                        launch acquired code pipeline model
                                in
                                ( launched, Cmd.batch [ cmd, compile acquired.handle model.code ] )

                            else
                                ( model, Cmd.none )

                        ( False, Just _, _ ) ->
                            ( model, Cmd.none )

                Acquiring ->
                    ( model, Cmd.none )

                Unavailable _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.CompileShaderErr { code, error, faults })) ->
            case ( model.gpu, code == model.code ) of
                ( Acquired acquired, True ) ->
                    ( { model | gpu = Acquired { acquired | draft = Invalid { error = error, faults = faults } } }, Cmd.none )

                ( Acquired { handle, rendered }, False ) ->
                    if rendered == Nothing && code == model.good then
                        ( model, compile handle model.code )

                    else
                        ( model, Cmd.none )

                ( Acquiring, _ ) ->
                    ( model, Cmd.none )

                ( Unavailable _, _ ) ->
                    ( model, Cmd.none )

        -- A lost device can't be used again, a new one can be acquired.
        GotInterop (Ok (Interop.GpuLost _)) ->
            ( { model | gpu = Acquiring }, acquire )

        GotInterop (Ok (Interop.CaptureOk { image })) ->
            captured (Just image) model

        GotInterop (Ok (Interop.CaptureErr _)) ->
            captured Nothing model

        GotInterop (Ok (Interop.ListDevicesOk { kind, order, devices })) ->
            case kind of
                Interop.Cam ->
                    let
                        ( input, action ) =
                            listed order devices model.cam

                        ( settled, cmd ) =
                            settle { model | cam = input }
                    in
                    ( settled, Cmd.batch [ camCmd action, cmd ] )

                Interop.Mic ->
                    let
                        ( input, action ) =
                            listed order devices model.mic

                        ( settled, cmd ) =
                            settle { model | mic = input }
                    in
                    ( settled, Cmd.batch [ micCmd action, cmd ] )

        GotInterop (Ok (Interop.ListDevicesErr { kind, error })) ->
            case kind of
                Interop.Cam ->
                    ( { model | cam = Unlisted error }, camCmd (drop (stream model.cam)) )

                Interop.Mic ->
                    ( { model | mic = Unlisted error }, micCmd (drop (stream model.mic)) )

        GotInterop (Ok (Interop.AcquireCamOk { device, cam })) ->
            Tuple.mapBoth (\input -> { model | cam = input }) camCmd (opened device cam model.cam)

        GotInterop (Ok (Interop.AcquireCamErr { device, error })) ->
            ( { model | cam = refused device error model.cam }, Cmd.none )

        GotInterop (Ok (Interop.CamLost { device })) ->
            Tuple.mapBoth (\input -> { model | cam = input }) camCmd (lost device model.cam)

        GotInterop (Ok (Interop.AcquireMicOk { device, mic })) ->
            Tuple.mapBoth (\input -> { model | mic = input }) micCmd (opened device mic model.mic)

        GotInterop (Ok (Interop.AcquireMicErr { device, error })) ->
            ( { model | mic = refused device error model.mic }, Cmd.none )

        GotInterop (Ok (Interop.MicLost { device })) ->
            Tuple.mapBoth (\input -> { model | mic = input }) micCmd (lost device model.mic)

        GotInterop (Ok (Interop.AcquireTabOk shared)) ->
            case model.tab of
                Opening ->
                    ( { model | tab = Open { handle = shared.tab, audio = shared.audio } }, Cmd.none )

                Closed ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseTab { tab = shared.tab }) )

                Open _ ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseTab { tab = shared.tab }) )

                Failed _ ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseTab { tab = shared.tab }) )

        GotInterop (Ok (Interop.AcquireTabErr { error })) ->
            case model.tab of
                Opening ->
                    ( { model | tab = Failed error }, Cmd.none )

                Closed ->
                    ( model, Cmd.none )

                Open _ ->
                    ( model, Cmd.none )

                Failed _ ->
                    ( model, Cmd.none )

        GotInterop (Ok Interop.TabLost) ->
            case model.tab of
                Open { handle } ->
                    ( { model | tab = Closed }, InteropPorts.fromElm (Interop.ReleaseTab { tab = handle }) )

                Closed ->
                    ( model, Cmd.none )

                Opening ->
                    ( model, Cmd.none )

                Failed _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadLocalStorageOk stored)) ->
            if stored.key == keys.settings then
                case Maybe.map (Decode.decodeString preference) stored.value of
                    Just (Ok decoded) ->
                        ( { model | preference = decoded }, Cmd.none )

                    Just (Err _) ->
                        ( model, Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

            else if stored.key == keys.session then
                case stored.value of
                    Just session ->
                        ( model, Task.perform (Restored session) Time.now )

                    Nothing ->
                        ( model, Cmd.none )

            else if stored.key == keys.draft then
                ( { model | code = Maybe.withDefault model.code stored.value }
                , InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.good })
                )

            else if stored.key == keys.good then
                ( { model | good = Maybe.withDefault model.good stored.value }, acquire )

            else if stored.key == keys.hud then
                ( { model | hud = stored.value |> Maybe.andThen String.toInt |> Maybe.map (clamp 0 100) |> Maybe.withDefault model.hud }, Cmd.none )

            else
                ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadLocalStorageErr { key })) ->
            if key == keys.draft then
                ( model, InteropPorts.fromElm (Interop.ReadLocalStorage { key = keys.good }) )

            else if key == keys.good then
                ( model, acquire )

            else
                ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteLocalStorageOk _)) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteLocalStorageErr _)) ->
            ( model, Cmd.none )

        GotInterop (Ok Interop.CopyOk) ->
            ( copied Copied model, Cmd.none )

        GotInterop (Ok (Interop.CopyErr _)) ->
            ( copied Uncopied model, Cmd.none )

        GotInterop (Ok Interop.ReplaceTextOk) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.ReplaceTextErr _)) ->
            case assist model.openai of
                Proposed proposal ->
                    if proposal.base == model.code then
                        react (CodeChanged (patched proposal)) model

                    else
                        ( model, Cmd.none )

                Resting ->
                    ( model, Cmd.none )

                Capturing _ ->
                    ( model, Cmd.none )

                Asking _ ->
                    ( model, Cmd.none )

                Declined _ ->
                    ( model, Cmd.none )

        FolderPressed ->
            ( { model | help = Dismissed }, InteropPorts.fromElm Interop.AcquireFolder )

        FilePicked name ->
            case model.folder of
                Mounted mounted ->
                    ( { model | pick = Loading name, help = Dismissed }
                    , InteropPorts.fromElm (Interop.ReadFile { folder = mounted.handle, name = name })
                    )

                Shut ->
                    ( model, Cmd.none )

                Barred _ ->
                    ( model, Cmd.none )

                Lapsed _ ->
                    ( model, Cmd.none )

                Listing _ ->
                    ( model, Cmd.none )

        FileShown ->
            ( model, select { start = 0, end = 0 } )

        FilesPressed ->
            case model.folder of
                Mounted _ ->
                    ( { model | help = Finding { query = "", place = 0 } }, Cmd.none )

                Lapsed lapsed ->
                    ( { model | folder = Listing lapsed }
                    , InteropPorts.fromElm (Interop.ListFolder { folder = lapsed.handle, name = lapsed.name })
                    )

                Listing _ ->
                    ( model, Cmd.none )

                Shut ->
                    react FolderPressed model

                Barred _ ->
                    react FolderPressed model

        FinderTyped query ->
            case model.help of
                Finding _ ->
                    ( { model | help = Finding { query = query, place = 0 } }, Cmd.none )

                Summoned ->
                    ( model, Cmd.none )

                Dismissed ->
                    ( model, Cmd.none )

        FinderMoved step ->
            case ( model.help, model.folder ) of
                ( Finding { query, place }, Mounted { files } ) ->
                    let
                        moved =
                            clamp 0 (List.length (sifted query files) - 1) (place + step)
                    in
                    ( { model | help = Finding { query = query, place = moved } }, within "finder-files" ("finder-file-" ++ String.fromInt moved) )

                ( Finding _, Shut ) ->
                    ( model, Cmd.none )

                ( Finding _, Barred _ ) ->
                    ( model, Cmd.none )

                ( Finding _, Lapsed _ ) ->
                    ( model, Cmd.none )

                ( Finding _, Listing _ ) ->
                    ( model, Cmd.none )

                ( Summoned, _ ) ->
                    ( model, Cmd.none )

                ( Dismissed, _ ) ->
                    ( model, Cmd.none )

        FinderEntered ->
            case ( model.help, model.folder ) of
                ( Finding { query, place }, Mounted { files } ) ->
                    case List.drop place (sifted query files) of
                        name :: _ ->
                            react (FilePicked name) model

                        [] ->
                            ( model, Cmd.none )

                ( Finding _, Shut ) ->
                    ( model, Cmd.none )

                ( Finding _, Barred _ ) ->
                    ( model, Cmd.none )

                ( Finding _, Lapsed _ ) ->
                    ( model, Cmd.none )

                ( Finding _, Listing _ ) ->
                    ( model, Cmd.none )

                ( Summoned, _ ) ->
                    ( model, Cmd.none )

                ( Dismissed, _ ) ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.AcquireFolderOk { folder, name })) ->
            ( { model | folder = Listing { handle = folder, name = name } }
            , InteropPorts.fromElm (Interop.ListFolder { folder = folder, name = name })
            )

        GotInterop (Ok (Interop.RecallFolderOk { folder, name })) ->
            ( { model | folder = Lapsed { handle = folder, name = name } }
            , InteropPorts.fromElm (Interop.ListFolder { folder = folder, name = name })
            )

        GotInterop (Ok (Interop.RecallFolderErr _)) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.ListFolderOk { name, files })) ->
            case remembered model.folder of
                Just found ->
                    if found.name /= name then
                        ( model, Cmd.none )

                    else
                        ( { model
                            | folder = Mounted { handle = found.handle, name = name, files = files }
                            , help =
                                case model.folder of
                                    Listing _ ->
                                        Finding { query = "", place = 0 }

                                    Shut ->
                                        model.help

                                    Barred _ ->
                                        model.help

                                    Lapsed _ ->
                                        model.help

                                    Mounted _ ->
                                        model.help
                          }
                        , Cmd.none
                        )

                Nothing ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.ListFolderErr { name, cause })) ->
            case model.folder of
                Lapsed lapsed ->
                    case cause of
                        Interop.AccessFailed message ->
                            if lapsed.name == name then
                                ( { model | folder = Barred message }, Cmd.none )

                            else
                                ( model, Cmd.none )

                        Interop.Denied ->
                            ( model, Cmd.none )

                Listing listing ->
                    if listing.name == name then
                        ( { model
                            | folder =
                                case cause of
                                    Interop.Denied ->
                                        Shut

                                    Interop.AccessFailed message ->
                                        Barred message
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                Shut ->
                    ( model, Cmd.none )

                Barred _ ->
                    ( model, Cmd.none )

                Mounted _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.AcquireFolderErr { cause })) ->
            case cause of
                Interop.Cancelled ->
                    ( model, Cmd.none )

                Interop.PickerFailed message ->
                    case model.folder of
                        Shut ->
                            ( { model | folder = Barred message }, Cmd.none )

                        Barred _ ->
                            ( { model | folder = Barred message }, Cmd.none )

                        Lapsed _ ->
                            ( model, Cmd.none )

                        Listing _ ->
                            ( model, Cmd.none )

                        Mounted _ ->
                            ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadFileOk { file, name, text })) ->
            case model.pick of
                Loading wanted ->
                    if wanted == name then
                        adopt { handle = file, name = name } text model

                    else
                        ( model, Cmd.none )

                Unasked ->
                    ( model, Cmd.none )

                Unread _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.ReadFileErr { name, error })) ->
            case model.pick of
                Loading wanted ->
                    if wanted == name then
                        ( { model | pick = Unread { name = name, error = error } }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Unasked ->
                    ( model, Cmd.none )

                Unread _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.RecallFileOk { file, name, text })) ->
            let
                reopened =
                    case model.pick of
                        Loading _ ->
                            ( model, Cmd.none )

                        Unasked ->
                            adopt { handle = file, name = name } text model

                        Unread _ ->
                            adopt { handle = file, name = name } text model
            in
            case model.file of
                Unpicked ->
                    reopened

                Dormant _ ->
                    reopened

                Synced _ ->
                    ( model, Cmd.none )

                Unsynced _ _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.RecallFileErr { cause })) ->
            case cause of
                Interop.Ungranted name ->
                    case model.file of
                        Unpicked ->
                            ( { model | file = Dormant name }, Cmd.none )

                        Dormant _ ->
                            ( model, Cmd.none )

                        Synced _ ->
                            ( model, Cmd.none )

                        Unsynced _ _ ->
                            ( model, Cmd.none )

                Interop.Unreadable gone ->
                    case model.file of
                        Unpicked ->
                            ( { model | pick = Unread gone }, Cmd.none )

                        Dormant _ ->
                            ( { model | file = Unpicked, pick = Unread gone }, Cmd.none )

                        Synced _ ->
                            ( model, Cmd.none )

                        Unsynced _ _ ->
                            ( model, Cmd.none )

                Interop.Unremembered ->
                    ( model, Cmd.none )

                Interop.ReopenFailed _ ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteFileOk { name })) ->
            case attached model.file of
                Just found ->
                    if found.name == name then
                        ( { model | file = Synced found }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.SaveFileOk { file, name, inside })) ->
            ( { model
                | file = Synced { handle = file, name = name }
                , pick = Unasked
                , folder =
                    case ( inside, model.folder ) of
                        ( True, Mounted mounted ) ->
                            Mounted { mounted | files = List.sort (name :: List.filter ((/=) name) mounted.files) }

                        ( False, Mounted _ ) ->
                            model.folder

                        ( _, Shut ) ->
                            model.folder

                        ( _, Barred _ ) ->
                            model.folder

                        ( _, Lapsed _ ) ->
                            model.folder

                        ( _, Listing _ ) ->
                            model.folder
              }
            , InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.draft, value = Nothing })
            )

        GotInterop (Ok (Interop.SaveFileErr { cause })) ->
            case cause of
                Interop.Cancelled ->
                    ( model, Cmd.none )

                Interop.PickerFailed message ->
                    case model.folder of
                        Shut ->
                            ( { model | folder = Barred message }, Cmd.none )

                        Barred _ ->
                            ( { model | folder = Barred message }, Cmd.none )

                        Lapsed _ ->
                            ( model, Cmd.none )

                        Listing _ ->
                            ( model, Cmd.none )

                        Mounted _ ->
                            ( model, Cmd.none )

        GotInterop (Ok (Interop.WriteFileErr { name, error })) ->
            case attached model.file of
                Just found ->
                    if found.name == name then
                        ( { model | file = Unsynced found error }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        RemotePressed ->
            case model.link of
                Linked peer _ ->
                    ( { model | link = Unlinked }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }), visit model "/" ]
                    )

                Unlinked ->
                    ( model, Task.perform Dialed Time.now )

                Hosting _ ->
                    ( { model | link = Unlinked }, visit model "/" )

                Paused _ ->
                    ( { model | link = Unlinked }, visit model "/" )

        Dialed now ->
            let
                code =
                    String.padLeft 4 '0' (String.fromInt (modBy 10000 (Time.posixToMillis now)))
            in
            ( { model | link = Hosting code }, Cmd.batch [ host code, visit model ("/" ++ code) ] )

        Redialed code ->
            if model.link /= Hosting code then
                ( model, Cmd.none )

            else if model.visibility == Browser.Events.Visible then
                ( model, host code )

            else
                ( { model | link = Paused code }, Cmd.none )

        VisibilityChanged visibility ->
            case ( visibility, model.link ) of
                ( Browser.Events.Visible, Paused code ) ->
                    ( { model | link = Hosting code, visibility = visibility }, host code )

                ( Browser.Events.Hidden, Paused _ ) ->
                    ( { model | visibility = visibility }, Cmd.none )

                ( _, Unlinked ) ->
                    ( { model | visibility = visibility }, Cmd.none )

                ( _, Hosting _ ) ->
                    ( { model | visibility = visibility }, Cmd.none )

                ( _, Linked _ _ ) ->
                    ( { model | visibility = visibility }, Cmd.none )

        LinkClicked (Browser.Internal url) ->
            ( model, Navigation.load (Url.toString url) )

        LinkClicked (Browser.External url) ->
            ( model, Navigation.load url )

        UrlChanged ->
            ( model, Cmd.none )

        RemoteMsg _ ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.Remote (Interop.AcquireRemoteOk { code, peer }))) ->
            case model.link of
                Hosting hosted ->
                    if hosted == code then
                        ( { model | link = Linked peer Blank }, mirror peer model )

                    else
                        ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )

                Unlinked ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )

                Paused _ ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )

                Linked _ _ ->
                    ( model, InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }) )

        GotInterop (Ok (Interop.Remote (Interop.AcquireRemoteErr { code }))) ->
            if model.link == Hosting code then
                ( model, Task.perform (\_ -> Redialed code) (Process.sleep 1000) )

            else
                ( model, Cmd.none )

        GotInterop (Ok (Interop.Remote (Interop.RemoteReceived { text }))) ->
            case ( model.link, Remote.decode text ) of
                ( Linked _ _, Just (Remote.Tap at) ) ->
                    react (Tapped at) model

                ( Linked _ _, Just (Remote.Flip number) ) ->
                    react (Switched number) model

                ( Linked _ _, Just (Remote.Press finger touch) ) ->
                    ( { model | pads = Dict.insert finger touch model.pads }, Cmd.none )

                ( Linked _ _, Just (Remote.Slide slider value) ) ->
                    ( { model | sliders = Dict.insert slider value model.sliders }, Cmd.none )

                ( Linked peer _, Just Remote.CameraOn ) ->
                    ( { model | link = Linked peer Filmed }, Cmd.none )

                ( Linked peer _, Just Remote.CameraOff ) ->
                    ( { model | link = Linked peer Blank }, Cmd.none )

                ( Linked _ _, Nothing ) ->
                    ( model, Cmd.none )

                ( Unlinked, _ ) ->
                    ( model, Cmd.none )

                ( Hosting _, _ ) ->
                    ( model, Cmd.none )

                ( Paused _, _ ) ->
                    ( model, Cmd.none )

        GotInterop (Ok (Interop.Remote Interop.AcquireRemoteCamOk)) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.Remote (Interop.AcquireRemoteCamErr _))) ->
            ( model, Cmd.none )

        GotInterop (Ok (Interop.Remote (Interop.RemoteLost { code }))) ->
            case model.link of
                Linked peer _ ->
                    ( { model | link = Hosting code, pads = Dict.map (\_ touch -> { touch | held = False }) model.pads }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.ReleaseRemote { peer = peer }), host code ]
                    )

                Unlinked ->
                    ( model, Cmd.none )

                Hosting _ ->
                    ( model, Cmd.none )

                Paused _ ->
                    ( model, Cmd.none )

        GotInterop (Err _) ->
            ( model, Cmd.none )


marked : String -> Cursors -> Maybe Marks
marked code cursors =
    case cursors of
        Single ->
            Nothing

        Multiple marks ->
            if marks.code == code then
                Just marks

            else
                Nothing

        Seeking _ ->
            Nothing


{-| The other cursors, while the textarea still has the code and the selection they were made for.
-}
beside : String -> Cursor.Range -> Cursors -> List Cursor.Range
beside code selection cursors =
    case marked code cursors of
        Just marks ->
            if marks.primary == selection then
                marks.others

            else
                []

        Nothing ->
            []


select : Cursor.Range -> Cmd Msg
select { start, end } =
    InteropPorts.fromElm (Interop.ReplaceText { id = "editor", from = start, to = start, text = "", start = start, end = end })


recode : String -> Model -> ( Model, Cmd Msg )
recode code model =
    let
        moved =
            { model
                | code = code
                , trap = Trapped
                , cursors =
                    case marked code model.cursors of
                        Just _ ->
                            model.cursors

                        Nothing ->
                            Single
            }

        changed =
            case assist model.openai of
                Declined _ ->
                    assisted Resting moved

                Proposed proposal ->
                    if patched proposal == code then
                        assisted Resting moved

                    else
                        moved

                Resting ->
                    moved

                Capturing _ ->
                    moved

                Asking _ ->
                    moved

        landed =
            case assist model.openai of
                Proposed proposal ->
                    if patched proposal == code then
                        reveal ("line-" ++ String.fromInt (Cursor.position proposal.plan.from code).line)

                    else
                        Cmd.none

                Resting ->
                    Cmd.none

                Capturing _ ->
                    Cmd.none

                Asking _ ->
                    Cmd.none

                Declined _ ->
                    Cmd.none
    in
    case model.gpu of
        Acquired acquired ->
            ( { changed
                | gpu =
                    case acquired.draft of
                        Invalid _ ->
                            model.gpu

                        Checking ->
                            Acquired { acquired | draft = Checking }

                        Rendering ->
                            Acquired { acquired | draft = Checking }

                        Valid _ ->
                            Acquired { acquired | draft = Checking }
              }
            , Cmd.batch [ compile acquired.handle code, landed ]
            )

        Acquiring ->
            ( changed, landed )

        Unavailable _ ->
            ( changed, landed )


adopt : Attached -> String -> Model -> ( Model, Cmd Msg )
adopt found text model =
    let
        ( changed, cmd ) =
            if text == model.code then
                ( model, Cmd.none )

            else
                recode text model
    in
    ( { changed
        | history = []
        , file = Synced found
        , pick = Unasked
        , gpu =
            case ( changed.gpu, text == model.code ) of
                ( Acquired acquired, False ) ->
                    Acquired { acquired | draft = Rendering }

                ( Acquired _, True ) ->
                    changed.gpu

                ( Acquiring, _ ) ->
                    changed.gpu

                ( Unavailable _, _ ) ->
                    changed.gpu
      }
    , Cmd.batch
        [ cmd
        , InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.draft, value = Nothing })
        , Browser.Dom.focus "editor"
            |> Task.andThen (\_ -> Browser.Dom.setViewportOf "scroller" 0 0)
            |> Task.attempt (\_ -> FileShown)
        ]
    )


replace : { code : String, caret : Int } -> Model -> ( Model, Cmd Msg )
replace target model =
    if model.code == target.code then
        ( model, Cmd.none )

    else
        ( { model | editor = Shown }, Task.attempt (\_ -> ResetReady target) (Browser.Dom.focus "editor") )


reveal : String -> Cmd Msg
reveal =
    within "scroller"


within : String -> String -> Cmd Msg
within scroller key =
    Task.map3
        (\mark box { viewport } ->
            let
                top =
                    mark.element.y - box.element.y + viewport.y
            in
            if top < viewport.y || top + mark.element.height > viewport.y + viewport.height then
                Browser.Dom.setViewportOf scroller viewport.x (top - viewport.height / 2)

            else
                Task.succeed ()
        )
        (Browser.Dom.getElement key)
        (Browser.Dom.getElement scroller)
        (Browser.Dom.getViewportOf scroller)
        |> Task.andThen identity
        |> Task.attempt (\_ -> Revealed)


advance : Progress -> Step -> Model -> ( Model, Cmd Msg )
advance progress step model =
    case progress of
        GotCode result ->
            case ( step, result ) of
                ( Requesting, Ok code ) ->
                    ( { model | openai = SigningIn (Linking code) }, Cmd.none )

                ( Requesting, Err error ) ->
                    ( { model | openai = Refused error }, Cmd.none )

                ( Linking _, _ ) ->
                    ( model, Cmd.none )

                ( Authenticating _, _ ) ->
                    ( model, Cmd.none )

                ( Exchanging, _ ) ->
                    ( model, Cmd.none )

                ( Fetching _, _ ) ->
                    ( model, Cmd.none )

        CodePressed ->
            case step of
                Linking code ->
                    ( { model | openai = SigningIn (Authenticating { code = code, polls = ceiling (15 * 60 / code.interval), clipboard = Copying }) }
                    , Cmd.batch [ InteropPorts.fromElm (Interop.Copy { text = code.user }), wait code ]
                    )

                Requesting ->
                    ( model, Cmd.none )

                Authenticating _ ->
                    ( model, Cmd.none )

                Exchanging ->
                    ( model, Cmd.none )

                Fetching _ ->
                    ( model, Cmd.none )

        PollDue ->
            case step of
                Authenticating { code } ->
                    ( model, ask (Polled >> SignInMsg) (Codex.poll code) )

                Requesting ->
                    ( model, Cmd.none )

                Linking _ ->
                    ( model, Cmd.none )

                Exchanging ->
                    ( model, Cmd.none )

                Fetching _ ->
                    ( model, Cmd.none )

        Polled result ->
            case ( step, result ) of
                ( Authenticating ({ code, polls } as authenticating), Ok Nothing ) ->
                    if polls <= 1 then
                        ( { model | openai = Refused "The code expired." }, Cmd.none )

                    else
                        ( { model | openai = SigningIn (Authenticating { authenticating | polls = polls - 1 }) }, wait code )

                ( Authenticating _, Ok (Just grant) ) ->
                    ( { model | openai = SigningIn Exchanging }, ask (GotSession >> SignInMsg) (Codex.exchange grant) )

                ( Authenticating _, Err error ) ->
                    ( { model | openai = Refused error }, Cmd.none )

                ( Requesting, _ ) ->
                    ( model, Cmd.none )

                ( Linking _, _ ) ->
                    ( model, Cmd.none )

                ( Exchanging, _ ) ->
                    ( model, Cmd.none )

                ( Fetching _, _ ) ->
                    ( model, Cmd.none )

        GotSession result ->
            case ( step, result ) of
                ( Exchanging, Ok session ) ->
                    ( { model | openai = SigningIn (Fetching session) }
                    , Cmd.batch
                        [ InteropPorts.fromElm (Interop.WriteLocalStorage { key = keys.session, value = Just (Codex.encode session) })
                        , ask (GotModels >> SignInMsg) (Codex.models session)
                        ]
                    )

                ( Exchanging, Err error ) ->
                    ( { model | openai = Refused error }, Cmd.none )

                ( Requesting, _ ) ->
                    ( model, Cmd.none )

                ( Linking _, _ ) ->
                    ( model, Cmd.none )

                ( Authenticating _, _ ) ->
                    ( model, Cmd.none )

                ( Fetching _, _ ) ->
                    ( model, Cmd.none )

        GotModels result ->
            case ( step, result ) of
                ( Fetching session, Ok models ) ->
                    case List.filter (\{ slug } -> Just slug == model.preference.model) models ++ models of
                        chosen :: _ ->
                            ( { model | openai = SignedIn { session = session, models = models, model = chosen, effort = level model.preference.effort chosen, speed = model.preference.speed, assist = Resting } }, Cmd.none )

                        [] ->
                            ( { model | openai = Refused "No models to pick." }, Cmd.none )

                ( Fetching _, Err error ) ->
                    ( { model | openai = Refused error }, Cmd.none )

                ( Requesting, _ ) ->
                    ( model, Cmd.none )

                ( Linking _, _ ) ->
                    ( model, Cmd.none )

                ( Authenticating _, _ ) ->
                    ( model, Cmd.none )

                ( Exchanging, _ ) ->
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
        , tracker = Just "openai"
        }


question : Chosen -> Question -> Maybe String -> Model -> ( Model, Cmd Msg )
question chosen { prompt, code } image model =
    ( assisted (Asking code) model
    , ask GotPatches
        (Assist.ask
            { session = chosen.session
            , model = chosen.model.slug
            , effort = chosen.effort
            , speed =
                case chosen.model.fastest of
                    Codex.Fast ->
                        chosen.speed

                    Codex.Standard ->
                        Codex.Standard
            , prompt = prompt
            , code = code
            , image = image
            }
        )
    )


captured : Maybe String -> Model -> ( Model, Cmd Msg )
captured image model =
    case model.openai of
        SignedIn chosen ->
            case chosen.assist of
                Capturing asked ->
                    question chosen asked image model

                Resting ->
                    ( model, Cmd.none )

                Asking _ ->
                    ( model, Cmd.none )

                Proposed _ ->
                    ( model, Cmd.none )

                Declined _ ->
                    ( model, Cmd.none )

        SignedOut ->
            ( model, Cmd.none )

        SigningIn _ ->
            ( model, Cmd.none )

        Refused _ ->
            ( model, Cmd.none )


wait : Codex.Code -> Cmd Msg
wait code =
    Task.perform (\_ -> SignInMsg PollDue) (Process.sleep (code.interval * 1000))


assist : OpenAi -> Assist
assist openai =
    case openai of
        SignedIn chosen ->
            chosen.assist

        SignedOut ->
            Resting

        SigningIn _ ->
            Resting

        Refused _ ->
            Resting


assisted : Assist -> Model -> Model
assisted changed model =
    case model.openai of
        SignedIn chosen ->
            { model | openai = SignedIn { chosen | assist = changed } }

        SignedOut ->
            model

        SigningIn _ ->
            model

        Refused _ ->
            model


patched : { base : String, plan : Assist.Plan } -> String
patched { base, plan } =
    String.left plan.from base ++ plan.text ++ String.dropLeft plan.to base


copied : Clipboard -> Model -> Model
copied outcome model =
    case model.openai of
        SigningIn step ->
            case step of
                Authenticating authenticating ->
                    case authenticating.clipboard of
                        Copying ->
                            { model | openai = SigningIn (Authenticating { authenticating | clipboard = outcome }) }

                        Copied ->
                            model

                        Uncopied ->
                            model

                Requesting ->
                    model

                Linking _ ->
                    model

                Exchanging ->
                    model

                Fetching _ ->
                    model

        SignedOut ->
            model

        SignedIn _ ->
            model

        Refused _ ->
            model


choose : (Chosen -> Chosen) -> Model -> ( Model, Cmd Msg )
choose change model =
    case model.openai of
        SignedIn chosen ->
            let
                changed =
                    change chosen
            in
            ( { model | openai = SignedIn changed, preference = { model = Just changed.model.slug, effort = changed.effort, speed = changed.speed } }
            , InteropPorts.fromElm
                (Interop.WriteLocalStorage
                    { key = keys.settings
                    , value =
                        Just
                            (Encode.encode 0
                                (Encode.object
                                    [ ( "model", Encode.string changed.model.slug )
                                    , ( "effort", Maybe.withDefault Encode.null (Maybe.map Encode.string changed.effort) )
                                    , ( "fast", Encode.bool (changed.speed == Codex.Fast) )
                                    ]
                                )
                            )
                    }
                )
            )

        SignedOut ->
            ( model, Cmd.none )

        SigningIn _ ->
            ( model, Cmd.none )

        Refused _ ->
            ( model, Cmd.none )


preference : Decode.Decoder Preference
preference =
    Decode.map3 Preference
        (Decode.field "model" (Decode.nullable Decode.string))
        (Decode.field "effort" (Decode.nullable Decode.string))
        (Decode.field "fast"
            (Decode.map
                (\fast ->
                    if fast then
                        Codex.Fast

                    else
                        Codex.Standard
                )
                Decode.bool
            )
        )


level : Maybe String -> Codex.Model -> Maybe String
level current picked =
    List.head (List.filter (\effort -> Just effort == current) picked.efforts ++ List.filterMap identity [ picked.effort ] ++ picked.efforts)


applicable : Model -> Bool
applicable model =
    case model.gpu of
        Acquired { rendered, draft } ->
            case draft of
                Checking ->
                    Maybe.map .code rendered /= Just model.code

                Valid _ ->
                    Maybe.map .code rendered /= Just model.code

                Rendering ->
                    False

                Invalid _ ->
                    False

        Acquiring ->
            False

        Unavailable _ ->
            False


open : Stream handle -> Maybe handle
open flow =
    case flow of
        Open handle ->
            Just handle

        Closed ->
            Nothing

        Opening ->
            Nothing

        Failed _ ->
            Nothing


audio : Uniform.Feed -> Maybe Interop.Mic -> List Uniform.Uniform -> List { offset : Int, audio : Interop.Mic }
audio wanted heard uniforms =
    case heard of
        Just handle ->
            List.filterMap
                (\{ offset, source } ->
                    if source == Uniform.Feed wanted then
                        Just { offset = offset, audio = handle }

                    else
                        Nothing
                )
                uniforms

        Nothing ->
            []



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    case model.page of
        Controller _ ->
            Sub.batch
                [ Sub.map GotInterop InteropPorts.toElm
                , Browser.Events.onVisibilityChange (Remote.VisibilityChanged >> RemoteMsg)
                ]

        Studio ->
            Sub.batch
                [ Sub.map GotInterop InteropPorts.toElm
                , Browser.Events.onVisibilityChange VisibilityChanged
                , Browser.Events.onResize Resized
                , Browser.Events.onKeyDown (Decode.map .message (stroke model))
                , Browser.Events.onMouseMove (Decode.map2 MouseMoved (Decode.field "clientX" Decode.float) (Decode.field "clientY" Decode.float))
                , case model.gpu of
                    Acquired _ ->
                        Browser.Events.onAnimationFrameDelta Ticked

                    Acquiring ->
                        Sub.none

                    Unavailable _ ->
                        Sub.none
                ]



-- VIEW


view : Model -> Html Msg
view model =
    case model.page of
        Controller remote ->
            Html.map RemoteMsg (Remote.view remote)

        Studio ->
            studio model


studio : Model -> Html Msg
studio model =
    let
        glyph =
            glyphs model.platform
    in
    div [ class "dark fixed inset-0 flex flex-col bg-black font-mono text-white", custom "keydown" (stroke model) ]
        [ canvas
            (id "canvas"
                :: class "absolute inset-0 size-full"
                :: (case model.viewport of
                        Just viewport ->
                            [ width viewport.width, height viewport.height ]

                        Nothing ->
                            []
                   )
            )
            []
        , div [ id "scroller", class "relative flex-1 overflow-auto", style "background-color" ("rgb(0 0 0 / " ++ String.fromInt model.hud ++ "%)"), classList [ ( "invisible", model.editor == Covered ) ] ]
            [ div [ class "grid min-h-full grid-cols-1 text-sm break-words" ]
                [ Html.Lazy.lazy3 gutter (faulty model.gpu) model.good model.code
                , Html.Lazy.lazy highlight model.code
                , Html.Lazy.lazy2 carets model.code model.cursors
                , Html.Lazy.lazy2 finds model.code model.cursors
                , Html.Lazy.lazy2 squiggles (faulty model.gpu) model.code
                , textarea
                    ([ class "col-start-1 row-start-1 resize-none overflow-hidden py-4 pr-4 pl-16 text-transparent caret-[#ff9e64]/70 outline-none [caret-shape:block]"
                     , class
                        (case model.cursors of
                            Single ->
                                "selection:bg-[#515c7e]/50"

                            Multiple _ ->
                                "selection:bg-transparent"

                            Seeking _ ->
                                "selection:bg-transparent"
                        )
                     , id "editor"
                     , spellcheck False
                     , value model.code
                     , on "input" (Decode.map2 (<|) (Decode.oneOf [ unwound, Decode.succeed CodeChanged ]) (Decode.at [ "target", "value" ] Decode.string))
                     , onMouseDown CaretMoved
                     , on "selectionchange" (Decode.map SelectionChanged head)
                     , on "blur" (Decode.succeed EditorBlurred)
                     ]
                        ++ (case model.cursors of
                                Multiple _ ->
                                    [ custom "beforeinput" (Decode.map (\msg -> { message = msg, stopPropagation = False, preventDefault = True }) typed) ]

                                Single ->
                                    []

                                Seeking _ ->
                                    []
                           )
                    )
                    []
                ]
            ]
        , case status model of
            Broken message ->
                div [ class "pointer-events-none absolute top-4 right-4 max-w-md text-sm whitespace-pre-wrap text-red-400 [paint-order:stroke_fill] [-webkit-text-stroke:3px_black]" ] [ text message ]

            Ready ->
                text ""

            Busy _ ->
                text ""
        , footer [ class "relative flex h-7 shrink-0 items-center justify-between gap-2 border-t bg-black px-1 font-sans text-sm text-foreground/80" ]
            [ div [ class "flex shrink-0 items-center gap-0.5" ]
                [ case status model of
                    Ready ->
                        tip "Shader running" Nothing (span [ class "mx-1.5 size-2 rounded-full bg-green-400", attribute "role" "img", attribute "aria-label" "Shader running" ] [])

                    Busy message ->
                        tip message Nothing (span [ class "mx-1.5 size-2 rounded-full bg-yellow-400", attribute "role" "img", attribute "aria-label" message ] [])

                    Broken message ->
                        tip message Nothing (span [ class "mx-1.5 size-2 rounded-full bg-red-400", attribute "role" "img", attribute "aria-label" message ] [])
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , library glyph.mod model.folder model.file
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , tip "Line and column" Nothing (Html.Lazy.lazy2 position model.caret model.code)
                , Html.Lazy.lazy2 tally model.code model.cursors
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , toggle Phosphor.videoCamera Phosphor.videoCameraSlash "camera" ( glyph.alt, [ "C" ] ) (CamPressed Interop.Next) (usage model.gpu).cam model.cam
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , toggle Phosphor.microphone Phosphor.microphoneSlash "microphone" ( glyph.alt, [ "M" ] ) (MicPressed Interop.Next) (usage model.gpu).mic model.mic
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , share glyph.alt (usage model.gpu).tab model.tab
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , pairing model.link
                ]
            , div [ class "pointer-events-none absolute left-1/2 hidden -translate-x-1/2 items-center gap-1.5 font-mono font-bold sm:flex" ]
                [ Phosphor.subtractSquare Phosphor.Bold |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
                , text "subtract"
                ]
            , div [ class "flex shrink-0 items-center gap-0.5" ]
                [ tip "Render" (Just ( glyph.mod, [ "↵" ] )) <|
                    button
                        (Button.toAttributes (Button.new |> Button.ghost |> Button.extraSmall)
                            ++ [ class "rounded-sm! px-1.5! text-sm! font-normal!", type_ "button", attribute "aria-label" "Render", disabled (not (applicable model)), onClick RenderPressed ]
                        )
                        [ text
                            (case model.platform of
                                Interop.Mac ->
                                    "⌘↵"

                                Interop.Other ->
                                    "Ctrl ↵"
                            )
                        ]
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , Html.Lazy.lazy switchboard model.switches
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , tapper glyph.alt model.tap
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , provider model.openai
                , Separator.new |> Separator.vertical |> Separator.toHtml [ class "my-2" ]
                , tip "Keyboard shortcuts" (Just ( glyph.mod, [ "K" ] )) <|
                    button
                        [ type_ "button"
                        , class "flex h-6 items-center rounded-sm px-1 outline-none hover:bg-muted hover:text-foreground"
                        , attribute "aria-label" "Keyboard shortcuts"
                        , onClick HelpPressed
                        ]
                        [ Phosphor.keyboard Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml [] ]
                ]
            ]
        , shortcuts glyph model.help
        , Html.Lazy.lazy2 finder model.folder model.help
        ]


glyphs : Interop.Platform -> { mod : String, alt : String, shift : String }
glyphs platform =
    case platform of
        Interop.Mac ->
            { mod = "⌘", alt = "⌥", shift = "⇧" }

        Interop.Other ->
            { mod = "Ctrl", alt = "Alt", shift = "Shift" }


position : Int -> String -> Html msg
position caret code =
    let
        { line, column } =
            Cursor.position caret code
    in
    span [ class "px-1.5 tabular-nums" ] [ text ("L" ++ String.fromInt line ++ ":C" ++ String.fromInt column) ]


tally : String -> Cursors -> Html msg
tally code cursors =
    case cursors of
        Seeking current ->
            let
                matches =
                    Cursor.same code current
            in
            span [ class "px-1.5 text-[#ff9e64] tabular-nums" ]
                [ text (String.fromInt (List.length (List.filter (\{ start } -> start <= current.start) matches)) ++ "/" ++ String.fromInt (List.length matches)) ]

        Single ->
            text ""

        Multiple _ ->
            text ""


combo : ( String, List String ) -> Html msg
combo ( key, rest ) =
    List.foldl Kbd.key (Kbd.new |> Kbd.key key) rest |> Kbd.toHtml []


tip : String -> Maybe ( String, List String ) -> Html msg -> Html msg
tip label shortcut item =
    Tooltip.new
        |> Tooltip.trigger item
        |> Tooltip.content
            (span [ class "min-w-0 wrap-anywhere whitespace-pre-wrap" ] [ text label ]
                :: List.map combo (List.filterMap identity [ shortcut ])
            )
        |> Tooltip.toHtml
            [ class "max-w-[min(28rem,calc(100vw-1rem))]! gap-4! rounded-lg! border bg-black! px-3! text-sm! text-foreground! [&+[data-slot=tooltip-arrow]]:hidden!"
            , class "**:data-[slot=kbd-group]:shrink-0 **:data-[slot=kbd]:shrink-0 **:data-[slot=kbd]:whitespace-nowrap **:data-[slot=kbd]:h-auto! **:data-[slot=kbd]:min-w-0! **:data-[slot=kbd]:bg-transparent! **:data-[slot=kbd]:p-0! **:data-[slot=kbd]:text-sm! **:data-[slot=kbd]:font-normal! **:data-[slot=kbd]:text-muted-foreground!"
            ]


tapper : String -> Tap -> Html Msg
tapper alt { times, bpm } =
    let
        label =
            "Tap tempo: " ++ String.fromInt (round bpm) ++ " BPM"
    in
    tip label (Just ( alt, [ "T" ] )) <|
        button
            [ type_ "button"
            , class "flex h-6 items-center gap-1 rounded-sm px-1 tabular-nums outline-none hover:bg-muted hover:text-foreground"
            , attribute "aria-label" label
            , custom "mousedown" (Decode.map (\at -> { message = Tapped at, stopPropagation = False, preventDefault = True }) (Decode.field "timeStamp" Decode.float))
            ]
            [ Phosphor.handTap Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
            , text (String.padLeft 3 '0' (String.fromInt (round bpm)))
            , Html.Keyed.node "span"
                [ class "flex" ]
                [ ( String.fromFloat bpm ++ " " ++ String.fromFloat (Maybe.withDefault 0 (List.head times))
                  , span [ class "size-2 animate-beat rounded-full bg-white", style "animation-duration" (String.fromFloat (60 / bpm) ++ "s") ] []
                  )
                ]
            ]


switchboard : Set.Set Int -> Html Msg
switchboard switches =
    div [ class "flex h-6 items-center gap-1 px-1 font-mono tabular-nums" ]
        (List.map
            (\number ->
                span
                    [ class
                        (if Set.member number switches then
                            "text-green-400"

                         else
                            "text-muted-foreground"
                        )
                    , attribute "aria-label"
                        ("Switch "
                            ++ String.fromInt number
                            ++ (if Set.member number switches then
                                    " on"

                                else
                                    " off"
                               )
                        )
                    ]
                    [ text (String.fromInt number) ]
            )
            (List.range 0 4)
        )


shortcuts : { mod : String, alt : String, shift : String } -> Help -> Html Msg
shortcuts { mod, alt, shift } help =
    Dialog.new
        |> Dialog.id "shortcuts"
        |> Dialog.open (help == Summoned) HelpDismissed
        |> Dialog.title [ text "Keyboard shortcuts" ]
        |> Dialog.description [ text "Write a WGSL shader and it renders behind the code. Comments such as // @time or // @cam.frame feed its uniforms and textures." ]
        |> Dialog.content
            [ dl [ class "grid grid-cols-[auto_1fr] items-center gap-x-4 gap-y-2 outline-none", tabindex -1, attribute "autofocus" "" ]
                (List.concatMap
                    (\( pressed, does ) ->
                        [ dt [] [ combo pressed ]
                        , dd [ class "text-muted-foreground" ] [ text does ]
                        ]
                    )
                    [ ( ( mod, [ "↵" ] ), "Render the shader" )
                    , ( ( mod, [ shift, "↵" ] ), "Ask Open AI about the comment" )
                    , ( ( "⇥", [] ), "Indent the selected lines" )
                    , ( ( shift, [ "⇥" ] ), "Outdent the selected lines" )
                    , ( ( mod, [ "/" ] ), "Comment or uncomment the selected lines" )
                    , ( ( mod, [ "D" ] ), "Select the word, then its next occurrence" )
                    , ( ( mod, [ "F" ] ), "Search the word at the caret: J previous, K next" )
                    , ( ( mod, [ "E" ] ), "Hide or show the editor" )
                    , ( ( mod, [ "P" ] ), "Open a folder, then a shader in it" )
                    , ( ( mod, [ "S" ] ), "Save the shader to a file that follows every edit" )
                    , ( ( mod, [ shift, "S" ] ), "Save the shader as a new file" )
                    , ( ( mod, [ "K" ] ), "Show or hide these shortcuts" )
                    , ( ( "Esc", [] ), "Leave search or cursors, cancel Open AI, free ⇥" )
                    , ( ( alt, [ "N" ] ), "Start a new shader from the demo code" )
                    , ( ( alt, [ "C" ] ), "Switch to the next camera, with " ++ shift ++ " the previous" )
                    , ( ( alt, [ "M" ] ), "Switch to the next microphone, with " ++ shift ++ " the previous" )
                    , ( ( alt, [ "S" ] ), "Share a tab, or stop sharing it" )
                    , ( ( alt, [ "T" ] ), "Tap the beat to set // @bpm" )
                    , ( ( alt, [ "- =" ] ), "Step the tempo down or up" )
                    , ( ( alt, [ "[ ]" ] ), "Fade the editor's backdrop out or in" )
                    , ( ( alt, [ "R" ] ), "Go back to the last rendered code" )
                    , ( ( alt, [ "0 – 4" ] ), "Switch // @toggle.0 to // @toggle.4 on or off" )
                    ]
                )
            ]
        |> Dialog.footer []
            [ button (Button.toAttributes (Button.new |> Button.outline |> Button.small) ++ [ type_ "button", onClick ResetPressed ]) [ text "Reset to the demo code" ] ]
        |> Dialog.toHtml [ class "font-sans sm:max-w-md" ]


faulty : Gpu -> List Interop.Fault
faulty gpu =
    case gpu of
        Acquired { draft } ->
            case draft of
                Invalid { faults } ->
                    faults

                Checking ->
                    []

                Rendering ->
                    []

                Valid _ ->
                    []

        Acquiring ->
            []

        Unavailable _ ->
            []


gutter : List Interop.Fault -> String -> String -> Html msg
gutter faults good code =
    let
        { added, deleted } =
            Diff.lines good code

        numbered =
            String.split "\n" code

        wedge place =
            span [ class "absolute left-0 border-y-4 border-l-6 border-y-transparent border-l-red-400", class place ] []
    in
    pre [ id "gutter", class "pointer-events-none col-start-1 row-start-1 py-4 whitespace-pre-wrap text-transparent", attribute "aria-hidden" "true" ]
        (List.indexedMap
            (\index line ->
                div [ id ("line-" ++ String.fromInt (index + 1)), class "relative min-h-[1lh] pr-4 pl-16" ]
                    [ if List.any (\fault -> fault.line == index + 1) faults then
                        span [ class "absolute top-[calc(0.5lh-0.25rem)] left-1.5 size-2 rounded-full bg-red-400" ] []

                      else
                        text ""
                    , if List.member (index + 1) added then
                        span [ class "absolute inset-y-0 left-0 w-0.75 bg-green-400" ] []

                      else
                        text ""
                    , if List.member (index + 1) deleted then
                        wedge "-top-1"

                      else
                        text ""
                    , if index + 1 == List.length numbered && List.member (index + 2) deleted then
                        wedge "-bottom-1"

                      else
                        text ""
                    , span [ class "absolute top-0 left-0 w-12 text-right text-[#565f89]" ] [ text (String.fromInt (index + 1)) ]
                    , text line
                    ]
            )
            numbered
        )


squiggles : List Interop.Fault -> String -> Html msg
squiggles faults code =
    if List.isEmpty faults then
        text ""

    else
        let
            wavy =
                "underline decoration-red-400 decoration-wavy [text-decoration-skip-ink:none]"

            ( last, drawn ) =
                List.foldl
                    (\{ start, end } ( upto, nodes ) ->
                        ( max upto end
                        , (if start == end then
                            span [ class "relative" ] [ span [ class "absolute top-0 left-0", class wavy ] [ text "\u{00A0}" ] ]

                           else
                            span [ class wavy ] [ text (String.slice (max upto start) (max upto end) code) ]
                          )
                            :: text (String.slice upto (max upto start) code)
                            :: nodes
                        )
                    )
                    ( 0, [] )
                    (List.sortBy .start faults)
        in
        pre [ class "pointer-events-none col-start-1 row-start-1 py-4 pr-4 pl-16 whitespace-pre-wrap text-transparent", attribute "aria-hidden" "true" ]
            (List.reverse (text (String.dropLeft last code) :: drawn))


carets : String -> Cursors -> Html msg
carets code cursors =
    case marked code cursors of
        Just { primary, others } ->
            let
                ( last, drawn ) =
                    List.foldl
                        (\range ( upto, nodes ) ->
                            ( range.end
                            , (if range == primary then
                                span [ id "cursor", class "bg-white text-black" ] [ text (String.slice range.start range.end code) ]

                               else if range.start == range.end then
                                span [ class "relative" ] [ span [ class "absolute top-0 left-0 h-[1lh] w-[1ch] bg-[#ff9e64]/70" ] [] ]

                               else
                                span [ class "bg-[#ff9e64] text-black" ] [ text (String.slice range.start range.end code) ]
                              )
                                :: text (String.slice upto range.start code)
                                :: nodes
                            )
                        )
                        ( 0, [] )
                        (List.sortBy .start (primary :: others))
            in
            pre [ class "pointer-events-none col-start-1 row-start-1 py-4 pr-4 pl-16 whitespace-pre-wrap text-transparent", attribute "aria-hidden" "true" ]
                (List.reverse (text (String.dropLeft last code) :: drawn))

        Nothing ->
            text ""


finds : String -> Cursors -> Html msg
finds code cursors =
    case cursors of
        Seeking current ->
            let
                ( last, drawn ) =
                    List.foldl
                        (\{ start, end } ( upto, nodes ) ->
                            ( end
                            , span
                                [ class "text-black"
                                , class
                                    (if start == current.start then
                                        "bg-white"

                                     else
                                        "bg-[#ff9e64]"
                                    )
                                ]
                                [ text (String.slice start end code) ]
                                :: text (String.slice upto start code)
                                :: nodes
                            )
                        )
                        ( 0, [] )
                        (Cursor.same code current)
            in
            pre [ class "pointer-events-none col-start-1 row-start-1 py-4 pr-4 pl-16 whitespace-pre-wrap text-transparent", attribute "aria-hidden" "true" ]
                (List.reverse (text (String.dropLeft last code) :: drawn))

        Single ->
            text ""

        Multiple _ ->
            text ""


highlight : String -> Html msg
highlight code =
    pre [ class "col-start-1 row-start-1 py-4 pr-4 pl-16 text-[#a9b1d6] whitespace-pre-wrap", attribute "aria-hidden" "true" ]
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
        plain words =
            Button.new |> Button.text words |> Button.ghost |> Button.extraSmall

        busy words =
            plain words |> Button.startIcon (Spinner.view [ class "size-3.5!" ]) |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", disabled True ]

        logo =
            Phosphor.openAiLogo Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
    in
    case openai of
        SignedOut ->
            plain "Open AI" |> Button.startIcon logo |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", onClick OpenAiPressed ] |> tip "Sign in to Open AI" Nothing

        Refused error ->
            plain "Open AI" |> Button.startIcon logo |> Button.destructive |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", onClick OpenAiPressed, attribute "aria-description" error ] |> tip error Nothing

        SigningIn step ->
            case step of
                Requesting ->
                    busy "Open AI"

                Linking code ->
                    plain code.user |> Button.startIcon logo |> Button.toAnchor [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", href Codex.verification, target "_blank", rel "noreferrer", onClick (SignInMsg CodePressed) ] |> tip "Copy the code and sign in" Nothing

                Authenticating { code, clipboard } ->
                    case clipboard of
                        Uncopied ->
                            busy ("Authenticating " ++ code.user)

                        Copying ->
                            busy "Authenticating"

                        Copied ->
                            busy "Authenticating"

                Exchanging ->
                    busy "Authenticating"

                Fetching _ ->
                    busy "Fetching models"

        SignedIn ({ models, model, effort, speed } as chosen) ->
            let
                menu =
                    DropdownMenu.new
                        |> DropdownMenu.id "openai"
                        |> DropdownMenu.trigger (class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!" :: (Button.new |> Button.ghost |> Button.extraSmall |> Button.toAttributes))
                            [ logo, text model.name ]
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
                                , [ case model.fastest of
                                        Codex.Fast ->
                                            DropdownMenu.checkboxItem (speed == Codex.Fast) [ onClick FastPressed ] [ text "Fast mode" ]

                                        Codex.Standard ->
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
                        |> tip "Ask Open AI" (Just ( "⌥", [ "↵" ] ))
                        |> List.singleton
                        |> span [ class "contents has-[:popover-open]:[&_[data-slot^=tooltip-]]:hidden!" ]

                generating =
                    plain "Generating"
                        |> Button.startIcon (Spinner.view [ class "size-3.5!" ])
                        |> Button.toHtml [ class "gap-1.5! rounded-sm! px-1.5! text-sm! font-normal!", onClick CancelPressed ]
                        |> tip "Cancel" (Just ( "⌥", [ "↵" ] ))
            in
            case chosen.assist of
                Capturing _ ->
                    generating

                Asking _ ->
                    generating

                Resting ->
                    menu

                Proposed _ ->
                    menu

                Declined _ ->
                    menu


toggle : Phosphor.Icon -> Phosphor.Icon -> String -> ( String, List String ) -> Msg -> Bool -> Input handle -> Html Msg
toggle on off name keys_ pressed used input =
    let
        chosen =
            case input of
                Picked { place, device } ->
                    Just ( place, device.label )

                Off ->
                    Nothing

                Unlisted _ ->
                    Nothing

        label =
            Maybe.withDefault ("No " ++ name) (Maybe.map Tuple.second chosen)
    in
    tip label (Just keys_) <|
        button
            [ type_ "button"
            , class "flex h-6 items-center gap-1 rounded-sm px-1 tabular-nums outline-none hover:bg-muted"
            , class (tint (need used (stream input)))
            , attribute "aria-label" label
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
            , text (String.fromInt (Maybe.withDefault 0 (Maybe.map Tuple.first chosen)))
            ]


type Need
    = Idle
    | Missing
    | Pending
    | Live
    | Dead


need : Bool -> Stream handle -> Need
need used flow =
    case ( flow, used ) of
        ( Open _, _ ) ->
            Live

        ( Failed _, _ ) ->
            Dead

        ( Opening, _ ) ->
            Pending

        ( Closed, True ) ->
            Missing

        ( Closed, False ) ->
            Idle


tint : Need -> String
tint wanted =
    case wanted of
        Missing ->
            "text-yellow-400"

        Live ->
            "text-green-400"

        Dead ->
            "text-red-400"

        Idle ->
            "hover:text-foreground"

        Pending ->
            "hover:text-foreground"


share : String -> Bool -> Stream handle -> Html Msg
share alt used flow =
    let
        label =
            case flow of
                Open _ ->
                    "Stop sharing the tab"

                Closed ->
                    "Share a tab"

                Opening ->
                    "Share a tab"

                Failed _ ->
                    "Share a tab"
    in
    tip label (Just ( alt, [ "S" ] )) <|
        button
            [ type_ "button"
            , class "flex h-6 items-center rounded-sm px-1 outline-none hover:bg-muted disabled:pointer-events-none disabled:opacity-50"
            , class (tint (need used flow))
            , attribute "aria-label" label
            , disabled (not used && open flow == Nothing)
            , onClick SharePressed
            ]
            [ Phosphor.browsers Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml [] ]


pairing : Link -> Html Msg
pairing link =
    let
        { label, wanted, code } =
            case link of
                Unlinked ->
                    { label = "Pair a phone remote", wanted = Idle, code = "" }

                Hosting hosted ->
                    { label = "Open /r/" ++ hosted ++ " on your phone", wanted = Missing, code = hosted }

                Paused hosted ->
                    { label = "Open /r/" ++ hosted ++ " on your phone", wanted = Missing, code = hosted }

                Linked _ _ ->
                    { label = "Unpair the phone remote", wanted = Live, code = "" }
    in
    tip label Nothing <|
        button
            [ type_ "button"
            , class "flex h-6 items-center gap-1 rounded-sm px-1 tabular-nums outline-none hover:bg-muted"
            , class (tint wanted)
            , attribute "aria-label" label
            , onClick RemotePressed
            ]
            [ Phosphor.deviceMobile Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
            , text code
            ]


library : String -> Folder -> File -> Html Msg
library mod folder file =
    let
        again name key msg =
            tip ("Reopen " ++ name) (Just ( mod, [ key ] )) <|
                button
                    [ type_ "button"
                    , class "flex h-6 items-center gap-1.5 rounded-sm px-1.5 outline-none hover:bg-muted"
                    , class (tint Missing)
                    , attribute "aria-label" ("Reopen " ++ name)
                    , onClick msg
                    ]
                    [ Phosphor.folder Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
                    , text name
                    ]

        inside label =
            tip "Open a file" (Just ( mod, [ "P" ] )) <|
                button
                    [ type_ "button"
                    , class "flex h-6 items-center gap-1.5 rounded-sm px-1.5 outline-none hover:bg-muted hover:text-foreground"
                    , id "folder"
                    , attribute "aria-label" "Open a file"
                    , onClick FilesPressed
                    ]
                    [ Phosphor.folderOpen Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
                    , text label
                    ]

        outside wanted label =
            tip "Open a folder" (Just ( mod, [ "P" ] )) <|
                button
                    [ type_ "button"
                    , class "flex h-6 items-center gap-1.5 rounded-sm px-1 outline-none hover:bg-muted"
                    , class (tint wanted)
                    , attribute "aria-label" "Open a folder"
                    , onClick FilesPressed
                    ]
                    [ Phosphor.folder Phosphor.Regular |> Phosphor.withClass "size-4" |> Phosphor.toHtml []
                    , text label
                    ]

        apart wanted =
            case file of
                Dormant name ->
                    again name "S" ReopenPressed

                Unpicked ->
                    outside wanted ""

                Synced { name } ->
                    outside wanted name

                Unsynced { name } _ ->
                    outside wanted name
    in
    case folder of
        Mounted mounted ->
            case file of
                Dormant name ->
                    again name "S" ReopenPressed

                Unpicked ->
                    inside mounted.name

                Synced { name } ->
                    inside name

                Unsynced { name } _ ->
                    inside name

        Lapsed lapsed ->
            case file of
                Dormant name ->
                    again name "S" ReopenPressed

                Unpicked ->
                    again lapsed.name "P" FilesPressed

                Synced { name } ->
                    outside Idle name

                Unsynced { name } _ ->
                    outside Idle name

        Barred _ ->
            apart Dead

        Shut ->
            apart Idle

        Listing _ ->
            apart Idle


finder : Folder -> Help -> Html Msg
finder folder help =
    let
        finding =
            case help of
                Finding found ->
                    Just found

                Summoned ->
                    Nothing

                Dismissed ->
                    Nothing

        { query, place } =
            Maybe.withDefault { query = "", place = 0 } finding

        files =
            case folder of
                Mounted mounted ->
                    sifted query mounted.files

                Shut ->
                    []

                Barred _ ->
                    []

                Lapsed _ ->
                    []

                Listing _ ->
                    []
    in
    Dialog.new
        |> Dialog.id "finder"
        |> Dialog.open (finding /= Nothing) HelpDismissed
        |> Dialog.hideCloseButton
        |> Dialog.content
            [ input
                [ type_ "text"
                , class "-mx-4 -mt-4 border-b bg-transparent px-4 py-3 text-base outline-none placeholder:text-muted-foreground"
                , placeholder "Search shaders…"
                , attribute "aria-label" "Search shaders"
                , attribute "autofocus" ""
                , spellcheck False
                , value query
                , onInput FinderTyped
                ]
                []
            , if List.isEmpty files then
                div [ class "px-2 py-1 text-muted-foreground" ] [ text "No .wgsl files found" ]

              else
                div [ id "finder-files", class "-mx-2 -my-2 flex max-h-80 flex-col overflow-y-auto", attribute "role" "listbox" ]
                    (List.indexedMap
                        (\index path ->
                            let
                                name =
                                    Maybe.withDefault path (List.head (List.reverse (String.split "/" path)))
                            in
                            button
                                [ type_ "button"
                                , id ("finder-file-" ++ String.fromInt index)
                                , class "flex shrink-0 items-baseline gap-2 rounded-md px-2 py-1.5 text-left outline-none hover:bg-muted/50 aria-selected:bg-muted"
                                , attribute "role" "option"
                                , attribute "aria-selected"
                                    (if index == place then
                                        "true"

                                     else
                                        "false"
                                    )
                                , tabindex -1
                                , onClick (FilePicked path)
                                ]
                                [ span [] [ text name ]
                                , span [ class "truncate text-xs text-muted-foreground" ] [ text (String.dropRight (String.length name) path) ]
                                ]
                        )
                        files
                    )
            ]
        |> Dialog.footer [ class "items-center sm:justify-between!" ]
            [ span [ class "text-xs text-muted-foreground" ] [ text "↑ ↓ to move, ↵ to open" ]
            , button (Button.toAttributes (Button.new |> Button.outline |> Button.small) ++ [ type_ "button", onClick FolderPressed ]) [ text "Open another folder" ]
            ]
        |> Dialog.toHtml [ class "self-start font-sans sm:mt-[12vh] sm:max-w-xl" ]


type Layer
    = Plain
    | Command
    | Option
    | Mixed


stroke : Model -> Decode.Decoder { message : Msg, stopPropagation : Bool, preventDefault : Bool }
stroke model =
    let
        claim msg =
            Decode.succeed { message = msg, stopPropagation = True, preventDefault = True }

        watch msg =
            Decode.succeed { message = msg, stopPropagation = True, preventDefault = False }
    in
    Decode.map8
        (\meta ctrl alt shift repeat key code at ->
            let
                ( mod, other ) =
                    case model.platform of
                        Interop.Mac ->
                            ( meta, ctrl )

                        Interop.Other ->
                            ( ctrl, meta )
            in
            { layer =
                case ( mod, other, alt ) of
                    ( False, False, False ) ->
                        Plain

                    ( True, False, False ) ->
                        Command

                    ( False, False, True ) ->
                        Option

                    ( True, False, True ) ->
                        Mixed

                    ( False, True, False ) ->
                        Mixed

                    ( True, True, False ) ->
                        Mixed

                    ( False, True, True ) ->
                        Mixed

                    ( True, True, True ) ->
                        Mixed
            , shift = shift
            , repeat = repeat
            , key = String.toLower key
            , code = code
            , at = at
            }
        )
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.field "altKey" Decode.bool)
        (Decode.field "shiftKey" Decode.bool)
        (Decode.field "repeat" Decode.bool)
        (Decode.field "key" Decode.string)
        (Decode.field "code" Decode.string)
        (Decode.field "timeStamp" Decode.float)
        |> Decode.andThen
            (\{ layer, shift, repeat, key, code, at } ->
                let
                    once msg =
                        claim
                            (if repeat then
                                KeyRepeated

                             else
                                msg
                            )

                    name =
                        if layer == Option then
                            code

                        else
                            key
                in
                case ( model.help, ( layer, shift, name ) ) of
                    ( Summoned, ( Command, False, "k" ) ) ->
                        once HelpDismissed

                    ( Summoned, _ ) ->
                        Decode.fail "not a shortcut"

                    ( Finding _, ( Command, False, "p" ) ) ->
                        once HelpDismissed

                    ( Finding _, ( Plain, False, "arrowdown" ) ) ->
                        claim (FinderMoved 1)

                    ( Finding _, ( Plain, False, "arrowup" ) ) ->
                        claim (FinderMoved -1)

                    ( Finding _, ( Plain, False, "enter" ) ) ->
                        once FinderEntered

                    ( Finding _, _ ) ->
                        Decode.fail "not a shortcut"

                    ( Dismissed, ( Command, False, "p" ) ) ->
                        once FilesPressed

                    ( Dismissed, ( Command, False, "k" ) ) ->
                        once HelpPressed

                    ( Dismissed, ( Command, False, "enter" ) ) ->
                        once RenderPressed

                    ( Dismissed, ( Command, True, "enter" ) ) ->
                        editing |> Decode.andThen (\{ value, start } -> once (AskPressed { prompt = Assist.comment start value, code = value }))

                    ( Dismissed, ( Command, _, "/" ) ) ->
                        editing |> Decode.andThen (\selected -> once (CommentPressed (Indent.comment selected)))

                    ( Dismissed, ( Command, False, "d" ) ) ->
                        editing |> Decode.andThen (\selected -> claim (OccurrencePressed selected))

                    ( Dismissed, ( Command, False, "f" ) ) ->
                        editing |> Decode.andThen (\selected -> once (SearchPressed selected))

                    ( Dismissed, ( Command, False, "e" ) ) ->
                        once HidePressed

                    ( Dismissed, ( Command, False, "s" ) ) ->
                        once SavePressed

                    ( Dismissed, ( Command, True, "s" ) ) ->
                        once SaveAsPressed

                    ( Dismissed, ( Command, False, "a" ) ) ->
                        watch CaretMoved

                    ( Dismissed, ( Option, False, "KeyC" ) ) ->
                        once (CamPressed Interop.Next)

                    ( Dismissed, ( Option, True, "KeyC" ) ) ->
                        once (CamPressed Interop.Previous)

                    ( Dismissed, ( Option, False, "KeyM" ) ) ->
                        once (MicPressed Interop.Next)

                    ( Dismissed, ( Option, True, "KeyM" ) ) ->
                        once (MicPressed Interop.Previous)

                    ( Dismissed, ( Option, False, "KeyS" ) ) ->
                        once SharePressed

                    ( Dismissed, ( Option, False, "KeyT" ) ) ->
                        once (Tapped at)

                    ( Dismissed, ( Option, False, "Equal" ) ) ->
                        claim (Nudged 1)

                    ( Dismissed, ( Option, False, "Minus" ) ) ->
                        claim (Nudged -1)

                    ( Dismissed, ( Option, False, "BracketRight" ) ) ->
                        claim (Faded 10)

                    ( Dismissed, ( Option, False, "BracketLeft" ) ) ->
                        claim (Faded -10)

                    ( Dismissed, ( Option, False, "KeyN" ) ) ->
                        once NewPressed

                    ( Dismissed, ( Option, False, "KeyR" ) ) ->
                        once RevertPressed

                    ( Dismissed, ( Plain, _, "tab" ) ) ->
                        case model.trap of
                            Trapped ->
                                editing |> Decode.andThen (\selected -> claim (TabPressed (Indent.tab shift selected)))

                            Released ->
                                Decode.fail "not a shortcut"

                    ( Dismissed, ( Plain, False, "escape" ) ) ->
                        case ( model.cursors, assist model.openai ) of
                            ( Multiple _, _ ) ->
                                watch CaretMoved

                            ( Seeking _, _ ) ->
                                watch CaretMoved

                            ( Single, Capturing _ ) ->
                                watch CancelPressed

                            ( Single, Asking _ ) ->
                                watch CancelPressed

                            ( Single, Resting ) ->
                                editing |> Decode.andThen (\_ -> watch TrapReleased)

                            ( Single, Proposed _ ) ->
                                editing |> Decode.andThen (\_ -> watch TrapReleased)

                            ( Single, Declined _ ) ->
                                editing |> Decode.andThen (\_ -> watch TrapReleased)

                    _ ->
                        let
                            unbound =
                                if List.member key [ "arrowleft", "arrowright", "arrowup", "arrowdown", "home", "end", "pageup", "pagedown" ] then
                                    watch CaretMoved

                                else
                                    case ( model.cursors, layer, key ) of
                                        ( Seeking _, Plain, "j" ) ->
                                            claim (MatchPressed Interop.Previous)

                                        ( Seeking _, Plain, "k" ) ->
                                            claim (MatchPressed Interop.Next)

                                        ( Seeking _, Plain, _ ) ->
                                            if String.length key == 1 || List.member key [ "enter", "backspace", "delete" ] then
                                                claim KeyRepeated

                                            else
                                                Decode.fail "not a shortcut"

                                        _ ->
                                            Decode.fail "not a shortcut"
                        in
                        case layer of
                            Option ->
                                case ( shift, List.filter (\number -> code == "Digit" ++ String.fromInt number) (List.range 0 4) ) of
                                    ( False, number :: _ ) ->
                                        once (Switched number)

                                    ( False, [] ) ->
                                        unbound

                                    ( True, _ ) ->
                                        unbound

                            Plain ->
                                unbound

                            Command ->
                                unbound

                            Mixed ->
                                unbound
            )


editing : Decode.Decoder { value : String, start : Int, end : Int }
editing =
    Decode.map3 (\content start end -> { value = content, start = start, end = end })
        (Decode.at [ "target", "value" ] Decode.string)
        (Decode.at [ "target", "selectionStart" ] Decode.int)
        (Decode.at [ "target", "selectionEnd" ] Decode.int)


head : Decode.Decoder Int
head =
    Decode.at [ "target", "selectionDirection" ] Decode.string
        |> Decode.andThen
            (\direction ->
                if direction == "backward" then
                    Decode.at [ "target", "selectionStart" ] Decode.int

                else
                    Decode.at [ "target", "selectionEnd" ] Decode.int
            )


{-| What a key is about to do to the code, to do it at every cursor instead. Words deleted
at once, a cut, an undo or a composed character fail the decoder, so they are left alone. So
is an edit of ours, which some browsers announce too.
-}
typed : Decode.Decoder Msg
typed =
    Decode.map2 Tuple.pair
        (Decode.maybe (Decode.at [ "target", "dataset", "replacing" ] Decode.string))
        (Decode.field "inputType" Decode.string)
        |> Decode.andThen
            (\( replacing, kind ) ->
                if replacing /= Nothing || kind == "insertCompositionText" then
                    Decode.fail "not a key"

                else if kind == "insertLineBreak" || kind == "insertParagraph" then
                    Decode.succeed (Cursor.Insert "\n")

                else if String.startsWith "insert" kind then
                    Decode.map Cursor.Insert (Decode.field "data" Decode.string)

                else if kind == "deleteContentBackward" then
                    Decode.succeed Cursor.Backspace

                else if kind == "deleteContentForward" then
                    Decode.succeed Cursor.Delete

                else
                    Decode.fail "not a key"
            )
        |> Decode.andThen
            (\input ->
                Decode.map3 (\content start end -> Typed { value = content, start = start, end = end, input = input })
                    (Decode.at [ "target", "value" ] Decode.string)
                    (Decode.at [ "target", "selectionStart" ] Decode.int)
                    (Decode.at [ "target", "selectionEnd" ] Decode.int)
            )


unwound : Decode.Decoder (String -> Msg)
unwound =
    Decode.field "inputType" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "historyUndo" || kind == "historyRedo" then
                    Decode.succeed Unwound

                else
                    Decode.fail "not an undo"
            )


type Status
    = Ready
    | Busy String
    | Broken String


status : Model -> Status
status model =
    case unsaved model.folder model.file model.pick of
        Just message ->
            Broken message

        Nothing ->
            let
                asking =
                    case health model of
                        Ready ->
                            Busy "Asking Open AI…"

                        Busy other ->
                            Busy ("Asking Open AI… · " ++ other)

                        Broken message ->
                            Broken message
            in
            case assist model.openai of
                Declined message ->
                    Broken ("Open AI: " ++ message)

                Capturing _ ->
                    asking

                Asking _ ->
                    asking

                Resting ->
                    health model

                Proposed _ ->
                    health model


health : Model -> Status
health model =
    case model.gpu of
        Acquiring ->
            Busy "Starting the GPU…"

        Unavailable error ->
            Broken ("WebGPU unavailable: " ++ error)

        Acquired { rendered, draft } ->
            case ( draft, rendered ) of
                ( Invalid { error }, _ ) ->
                    Broken error

                ( _, Nothing ) ->
                    Busy "Compiling the shader…"

                ( _, Just _ ) ->
                    case
                        List.head
                            (List.filterMap identity
                                [ failed "Camera" (stream model.cam)
                                , failed "Microphone" (stream model.mic)
                                , failed "Shared tab" model.tab
                                , case model.openai of
                                    Refused message ->
                                        Just ("Open AI: " ++ message)

                                    SignedOut ->
                                        Nothing

                                    SigningIn _ ->
                                        Nothing

                                    SignedIn _ ->
                                        Nothing
                                ]
                            )
                    of
                        Just message ->
                            Broken message

                        Nothing ->
                            let
                                used =
                                    usage model.gpu
                            in
                            case List.filterMap identity [ pending "Pick a camera" "Opening the camera…" (need used.cam (stream model.cam)), pending "Pick a microphone" "Opening the microphone…" (need used.mic (stream model.mic)), pending "Share a tab" "Waiting for a tab…" (need used.tab model.tab), silent used.sound model.tab, unfilmed used.remote model.link ] of
                                [] ->
                                    Ready

                                hints ->
                                    Busy (String.join " · " hints)


failed : String -> Stream handle -> Maybe String
failed name flow =
    case flow of
        Failed message ->
            Just (name ++ ": " ++ message)

        Closed ->
            Nothing

        Opening ->
            Nothing

        Open _ ->
            Nothing


unfilmed : Bool -> Link -> Maybe String
unfilmed used link =
    case ( used, link ) of
        ( False, _ ) ->
            Nothing

        ( True, Linked _ Filmed ) ->
            Nothing

        ( True, Linked _ Blank ) ->
            Just "Start the camera on the phone remote"

        ( True, Unlinked ) ->
            Just "Pair a phone remote"

        ( True, Hosting _ ) ->
            Just "Pair a phone remote"

        ( True, Paused _ ) ->
            Just "Pair a phone remote"


silent : Bool -> Stream { handle : Interop.Tab, audio : Interop.Sound } -> Maybe String
silent used flow =
    case ( used, flow ) of
        ( True, Open shared ) ->
            case shared.audio of
                Interop.Audible ->
                    Nothing

                Interop.Silent ->
                    Just "The shared tab has no audio"

        ( True, Closed ) ->
            Nothing

        ( True, Opening ) ->
            Nothing

        ( True, Failed _ ) ->
            Nothing

        ( False, _ ) ->
            Nothing


pending : String -> String -> Need -> Maybe String
pending missing opening wanted =
    case wanted of
        Pending ->
            Just opening

        Missing ->
            Just missing

        Idle ->
            Nothing

        Live ->
            Nothing

        Dead ->
            Nothing
