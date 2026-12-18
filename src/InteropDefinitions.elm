module InteropDefinitions exposing (Flags, FromElm(..), ToElm(..), interop)

import Json.Decode
import TsJson.Decode as TsDecode exposing (Decoder)
import TsJson.Encode as TsEncode exposing (Encoder)


interop :
    { toElm : Decoder ToElm
    , fromElm : Encoder FromElm
    , flags : Decoder Flags
    }
interop =
    { toElm = toElm
    , fromElm = fromElm
    , flags = flags
    }


{-| `gpu` and `pipeline` are WebGPU objects that TypeScript made. Elm keeps them and hands
them back, it never looks inside.
-}
type FromElm
    = AcquireGpu { canvas : String }
    | CompileShader { gpu : Json.Decode.Value, code : String }
    | Draw { gpu : Json.Decode.Value, pipeline : Json.Decode.Value, width : Int, height : Int, time : Float }


type ToElm
    = AcquireGpuOk { gpu : Json.Decode.Value }
    | AcquireGpuErr { error : String }
    | CompileShaderOk { pipeline : Json.Decode.Value }
    | CompileShaderErr { error : String }
    | GpuLost { error : String }


type alias Flags =
    ()


fromElm : Encoder FromElm
fromElm =
    TsEncode.union
        (\acquireGpu compileShader draw value ->
            case value of
                AcquireGpu data ->
                    acquireGpu data

                CompileShader data ->
                    compileShader data

                Draw data ->
                    draw data
        )
        |> TsEncode.variantTagged "AcquireGpu"
            (TsEncode.object
                [ TsEncode.required "canvas" .canvas TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "CompileShader"
            (TsEncode.object
                [ TsEncode.required "gpu" .gpu TsEncode.value
                , TsEncode.required "code" .code TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "Draw"
            (TsEncode.object
                [ TsEncode.required "gpu" .gpu TsEncode.value
                , TsEncode.required "pipeline" .pipeline TsEncode.value
                , TsEncode.required "width" .width TsEncode.int
                , TsEncode.required "height" .height TsEncode.int
                , TsEncode.required "time" .time TsEncode.float
                ]
            )
        |> TsEncode.buildUnion


toElm : Decoder ToElm
toElm =
    TsDecode.discriminatedUnion "tag"
        [ ( "AcquireGpuOk", TsDecode.map (\gpu -> AcquireGpuOk { gpu = gpu }) (TsDecode.field "gpu" TsDecode.value) )
        , ( "AcquireGpuErr", TsDecode.map (\error -> AcquireGpuErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "CompileShaderOk", TsDecode.map (\pipeline -> CompileShaderOk { pipeline = pipeline }) (TsDecode.field "pipeline" TsDecode.value) )
        , ( "CompileShaderErr", TsDecode.map (\error -> CompileShaderErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "GpuLost", TsDecode.map (\error -> GpuLost { error = error }) (TsDecode.field "error" TsDecode.string) )
        ]


flags : Decoder Flags
flags =
    TsDecode.null ()
