module InteropDefinitions exposing (Flags, FromElm(..), ToElm(..), interop)

import Json.Decode
import Json.Encode
import TsJson.Decode as TsDecode exposing (Decoder)
import TsJson.Encode as TsEncode exposing (Encoder)
import Uniform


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
    | Draw { gpu : Json.Decode.Value, pipeline : Json.Decode.Value, uniforms : List { offset : Int, scalar : Uniform.Scalar, values : List Float } }


type ToElm
    = AcquireGpuOk { gpu : Json.Decode.Value }
    | AcquireGpuErr { error : String }
    | CompileShaderOk { pipeline : Json.Decode.Value, code : String }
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
                , TsEncode.required "uniforms"
                    .uniforms
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "offset" .offset TsEncode.int
                            , TsEncode.required "scalar" .scalar scalar
                            , TsEncode.required "values" .values (TsEncode.list TsEncode.float)
                            ]
                        )
                    )
                ]
            )
        |> TsEncode.buildUnion


scalar : Encoder Uniform.Scalar
scalar =
    TsEncode.union
        (\f32 i32 u32 value ->
            case value of
                Uniform.F32 ->
                    f32

                Uniform.I32 ->
                    i32

                Uniform.U32 ->
                    u32
        )
        |> TsEncode.variantLiteral (Json.Encode.string "F32")
        |> TsEncode.variantLiteral (Json.Encode.string "I32")
        |> TsEncode.variantLiteral (Json.Encode.string "U32")
        |> TsEncode.buildUnion


toElm : Decoder ToElm
toElm =
    TsDecode.discriminatedUnion "tag"
        [ ( "AcquireGpuOk", TsDecode.map (\gpu -> AcquireGpuOk { gpu = gpu }) (TsDecode.field "gpu" TsDecode.value) )
        , ( "AcquireGpuErr", TsDecode.map (\error -> AcquireGpuErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "CompileShaderOk", TsDecode.map2 (\pipeline code -> CompileShaderOk { pipeline = pipeline, code = code }) (TsDecode.field "pipeline" TsDecode.value) (TsDecode.field "code" TsDecode.string) )
        , ( "CompileShaderErr", TsDecode.map (\error -> CompileShaderErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "GpuLost", TsDecode.map (\error -> GpuLost { error = error }) (TsDecode.field "error" TsDecode.string) )
        ]


flags : Decoder Flags
flags =
    TsDecode.null ()
