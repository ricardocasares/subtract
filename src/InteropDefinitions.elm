module InteropDefinitions exposing (Access(..), Cam, Fault, File, Flags, Folder, FromElm(..), Gpu, Kind(..), Mic, Order(..), Peer, Picker(..), Pipeline, Platform(..), Recall, RemoteEvent(..), Reopen(..), Role(..), Sound(..), Tab, ToElm(..), interop, sound)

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


type Gpu
    = GpuHandle Json.Decode.Value


type Pipeline
    = PipelineHandle Json.Decode.Value


type alias Fault =
    { line : Int
    , start : Int
    , end : Int
    }


type Cam
    = CamHandle Json.Decode.Value


type Mic
    = MicHandle Json.Decode.Value


type Tab
    = TabHandle Json.Decode.Value


type Peer
    = PeerHandle Json.Decode.Value


type Folder
    = FolderHandle Json.Decode.Value


type File
    = FileHandle Json.Decode.Value


sound : Tab -> Mic
sound (TabHandle value) =
    MicHandle value


type FromElm
    = AcquireGpu { canvas : String }
    | CompileShader { gpu : Gpu, code : String, cams : List Int, spectra : List Int, samplers : List Int }
    | Draw { gpu : Gpu, pipeline : Pipeline, uniforms : List { offset : Int, scalar : Uniform.Scalar, values : List Float }, cams : List { binding : Int, cam : Cam }, tabs : List { binding : Int, tab : Tab }, peers : List { binding : Int, peer : Peer }, spectra : List { binding : Int, audio : Mic }, samplers : List Int, volumes : List { offset : Int, audio : Mic }, bands : List { offset : Int, audio : Mic }, capture : Bool }
    | ListDevices { kind : Kind, order : Order }
    | AcquireCam { device : String }
    | ReleaseCam { cam : Cam }
    | AcquireMic { device : String }
    | ReleaseMic { mic : Mic }
    | AcquireTab
    | ReleaseTab { tab : Tab }
    | ReadLocalStorage { key : String }
    | WriteLocalStorage { key : String, value : Maybe String }
    | Copy { text : String }
    | ReplaceText { id : String, from : Int, to : Int, text : String, start : Int, end : Int }
    | AcquireRemote { code : String, role : Role }
    | SendRemote { peer : Peer, text : String }
    | ReleaseRemote { peer : Peer }
    | AcquireRemoteCam { peer : Peer }
    | ReleaseRemoteCam { peer : Peer }
    | AcquireFolder
    | RecallFolder
    | ListFolder { folder : Folder, name : String }
    | ReadFile { folder : Folder, name : String }
    | WriteFile { file : File, name : String, text : String }
    | SaveFile { folder : Maybe Folder, name : String, text : String }
    | RecallFile
    | ReleaseFile


type Role
    = Host
    | Guest


type Kind
    = Cam
    | Mic


type Sound
    = Audible
    | Silent


type Picker
    = Cancelled
    | PickerFailed String


type Access
    = Denied
    | AccessFailed String


type Recall
    = Forgotten
    | RecallFailed String


type Reopen
    = Unremembered
    | Ungranted String
    | Unreadable { name : String, error : String }
    | ReopenFailed String


type ToElm
    = AcquireGpuOk { gpu : Gpu }
    | AcquireGpuErr { error : String }
    | CompileShaderOk { pipeline : Pipeline, code : String }
    | CompileShaderErr { code : String, error : String, faults : List Fault }
    | GpuLost { error : String }
    | CaptureOk { image : String }
    | CaptureErr { error : String }
    | ListDevicesOk { kind : Kind, order : Order, devices : List { id : String, label : String } }
    | ListDevicesErr { kind : Kind, error : String }
    | AcquireCamOk { device : String, cam : Cam }
    | AcquireCamErr { device : String, error : String }
    | CamLost { device : String }
    | AcquireMicOk { device : String, mic : Mic }
    | AcquireMicErr { device : String, error : String }
    | MicLost { device : String }
    | AcquireTabOk { tab : Tab, audio : Sound }
    | AcquireTabErr { error : String }
    | TabLost
    | ReadLocalStorageOk { key : String, value : Maybe String }
    | ReadLocalStorageErr { key : String, error : String }
    | WriteLocalStorageOk { key : String }
    | WriteLocalStorageErr { key : String, error : String }
    | CopyOk
    | CopyErr { error : String }
    | ReplaceTextOk
    | ReplaceTextErr { error : String }
    | Remote RemoteEvent
    | AcquireFolderOk { folder : Folder, name : String }
    | AcquireFolderErr { cause : Picker }
    | RecallFolderOk { folder : Folder, name : String }
    | RecallFolderErr { cause : Recall }
    | ListFolderOk { name : String, files : List String }
    | ListFolderErr { name : String, cause : Access }
    | ReadFileOk { file : File, name : String, text : String }
    | ReadFileErr { name : String, error : String }
    | WriteFileOk { name : String }
    | WriteFileErr { name : String, error : String }
    | SaveFileOk { file : File, name : String, inside : Bool }
    | SaveFileErr { cause : Picker }
    | RecallFileOk { file : File, name : String, text : String }
    | RecallFileErr { cause : Reopen }


type RemoteEvent
    = AcquireRemoteOk { code : String, peer : Peer }
    | AcquireRemoteErr { code : String, error : String }
    | RemoteReceived { text : String }
    | RemoteLost { code : String }
    | AcquireRemoteCamOk
    | AcquireRemoteCamErr { error : String }


type alias Flags =
    { platform : Platform }


type Platform
    = Mac
    | Other


type Order
    = Next
    | Previous


fromElm : Encoder FromElm
fromElm =
    TsEncode.union
        (\acquireGpu compileShader draw listDevices acquireCam releaseCam acquireMic releaseMic acquireTab releaseTab readLocalStorage writeLocalStorage copy replaceText acquireRemote sendRemote releaseRemote acquireRemoteCam releaseRemoteCam acquireFolder recallFolder listFolder readFile writeFile saveFile recallFile releaseFile value ->
            case value of
                AcquireGpu data ->
                    acquireGpu data

                CompileShader data ->
                    compileShader data

                Draw data ->
                    draw data

                ListDevices data ->
                    listDevices data

                AcquireCam data ->
                    acquireCam data

                ReleaseCam data ->
                    releaseCam data

                AcquireMic data ->
                    acquireMic data

                ReleaseMic data ->
                    releaseMic data

                AcquireTab ->
                    acquireTab

                ReleaseTab data ->
                    releaseTab data

                ReadLocalStorage data ->
                    readLocalStorage data

                WriteLocalStorage data ->
                    writeLocalStorage data

                Copy data ->
                    copy data

                ReplaceText data ->
                    replaceText data

                AcquireRemote data ->
                    acquireRemote data

                SendRemote data ->
                    sendRemote data

                ReleaseRemote data ->
                    releaseRemote data

                AcquireRemoteCam data ->
                    acquireRemoteCam data

                ReleaseRemoteCam data ->
                    releaseRemoteCam data

                AcquireFolder ->
                    acquireFolder

                RecallFolder ->
                    recallFolder

                ListFolder data ->
                    listFolder data

                ReadFile data ->
                    readFile data

                WriteFile data ->
                    writeFile data

                SaveFile data ->
                    saveFile data

                RecallFile ->
                    recallFile

                ReleaseFile ->
                    releaseFile
        )
        |> TsEncode.variantTagged "AcquireGpu"
            (TsEncode.object
                [ TsEncode.required "canvas" .canvas TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "CompileShader"
            (TsEncode.object
                [ TsEncode.required "gpu" .gpu gpuHandle
                , TsEncode.required "code" .code TsEncode.string
                , TsEncode.required "cams" .cams (TsEncode.list TsEncode.int)
                , TsEncode.required "spectra" .spectra (TsEncode.list TsEncode.int)
                , TsEncode.required "samplers" .samplers (TsEncode.list TsEncode.int)
                ]
            )
        |> TsEncode.variantTagged "Draw"
            (TsEncode.object
                [ TsEncode.required "gpu" .gpu gpuHandle
                , TsEncode.required "pipeline" .pipeline pipelineHandle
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
                , TsEncode.required "cams"
                    .cams
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "binding" .binding TsEncode.int
                            , TsEncode.required "cam" .cam camHandle
                            ]
                        )
                    )
                , TsEncode.required "tabs"
                    .tabs
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "binding" .binding TsEncode.int
                            , TsEncode.required "tab" .tab tabHandle
                            ]
                        )
                    )
                , TsEncode.required "peers"
                    .peers
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "binding" .binding TsEncode.int
                            , TsEncode.required "peer" .peer peerHandle
                            ]
                        )
                    )
                , TsEncode.required "spectra"
                    .spectra
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "binding" .binding TsEncode.int
                            , TsEncode.required "audio" .audio micHandle
                            ]
                        )
                    )
                , TsEncode.required "samplers" .samplers (TsEncode.list TsEncode.int)
                , TsEncode.required "volumes" .volumes (TsEncode.list audio)
                , TsEncode.required "bands" .bands (TsEncode.list audio)
                , TsEncode.required "capture" .capture TsEncode.bool
                ]
            )
        |> TsEncode.variantTagged "ListDevices"
            (TsEncode.object
                [ TsEncode.required "kind"
                    .kind
                    (TsEncode.union
                        (\cam mic value ->
                            case value of
                                Cam ->
                                    cam

                                Mic ->
                                    mic
                        )
                        |> TsEncode.variantLiteral (Json.Encode.string "Cam")
                        |> TsEncode.variantLiteral (Json.Encode.string "Mic")
                        |> TsEncode.buildUnion
                    )
                , TsEncode.required "order"
                    .order
                    (TsEncode.union
                        (\forward backward value ->
                            case value of
                                Next ->
                                    forward

                                Previous ->
                                    backward
                        )
                        |> TsEncode.variantLiteral (Json.Encode.string "Next")
                        |> TsEncode.variantLiteral (Json.Encode.string "Previous")
                        |> TsEncode.buildUnion
                    )
                ]
            )
        |> TsEncode.variantTagged "AcquireCam"
            (TsEncode.object
                [ TsEncode.required "device" .device TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "ReleaseCam"
            (TsEncode.object
                [ TsEncode.required "cam" .cam camHandle
                ]
            )
        |> TsEncode.variantTagged "AcquireMic"
            (TsEncode.object
                [ TsEncode.required "device" .device TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "ReleaseMic"
            (TsEncode.object
                [ TsEncode.required "mic" .mic micHandle
                ]
            )
        |> TsEncode.variant0 "AcquireTab"
        |> TsEncode.variantTagged "ReleaseTab"
            (TsEncode.object
                [ TsEncode.required "tab" .tab tabHandle
                ]
            )
        |> TsEncode.variantTagged "ReadLocalStorage"
            (TsEncode.object
                [ TsEncode.required "key" .key TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "WriteLocalStorage"
            (TsEncode.object
                [ TsEncode.required "key" .key TsEncode.string
                , TsEncode.required "value" .value (TsEncode.maybe TsEncode.string)
                ]
            )
        |> TsEncode.variantTagged "Copy"
            (TsEncode.object
                [ TsEncode.required "text" .text TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "ReplaceText"
            (TsEncode.object
                [ TsEncode.required "id" .id TsEncode.string
                , TsEncode.required "from" .from TsEncode.int
                , TsEncode.required "to" .to TsEncode.int
                , TsEncode.required "text" .text TsEncode.string
                , TsEncode.required "start" .start TsEncode.int
                , TsEncode.required "end" .end TsEncode.int
                ]
            )
        |> TsEncode.variantTagged "AcquireRemote"
            (TsEncode.object
                [ TsEncode.required "code" .code TsEncode.string
                , TsEncode.required "role"
                    .role
                    (TsEncode.union
                        (\host guest value ->
                            case value of
                                Host ->
                                    host

                                Guest ->
                                    guest
                        )
                        |> TsEncode.variantLiteral (Json.Encode.string "Host")
                        |> TsEncode.variantLiteral (Json.Encode.string "Guest")
                        |> TsEncode.buildUnion
                    )
                ]
            )
        |> TsEncode.variantTagged "SendRemote"
            (TsEncode.object
                [ TsEncode.required "peer" .peer peerHandle
                , TsEncode.required "text" .text TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "ReleaseRemote"
            (TsEncode.object
                [ TsEncode.required "peer" .peer peerHandle
                ]
            )
        |> TsEncode.variantTagged "AcquireRemoteCam"
            (TsEncode.object
                [ TsEncode.required "peer" .peer peerHandle
                ]
            )
        |> TsEncode.variantTagged "ReleaseRemoteCam"
            (TsEncode.object
                [ TsEncode.required "peer" .peer peerHandle
                ]
            )
        |> TsEncode.variant0 "AcquireFolder"
        |> TsEncode.variant0 "RecallFolder"
        |> TsEncode.variantTagged "ListFolder"
            (TsEncode.object
                [ TsEncode.required "folder" .folder folderHandle
                , TsEncode.required "name" .name TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "ReadFile"
            (TsEncode.object
                [ TsEncode.required "folder" .folder folderHandle
                , TsEncode.required "name" .name TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "WriteFile"
            (TsEncode.object
                [ TsEncode.required "file" .file fileHandle
                , TsEncode.required "name" .name TsEncode.string
                , TsEncode.required "text" .text TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "SaveFile"
            (TsEncode.object
                [ TsEncode.required "folder" .folder (TsEncode.maybe folderHandle)
                , TsEncode.required "name" .name TsEncode.string
                , TsEncode.required "text" .text TsEncode.string
                ]
            )
        |> TsEncode.variant0 "RecallFile"
        |> TsEncode.variant0 "ReleaseFile"
        |> TsEncode.buildUnion


gpuHandle : Encoder Gpu
gpuHandle =
    TsEncode.map (\(GpuHandle value) -> value) TsEncode.value


pipelineHandle : Encoder Pipeline
pipelineHandle =
    TsEncode.map (\(PipelineHandle value) -> value) TsEncode.value


camHandle : Encoder Cam
camHandle =
    TsEncode.map (\(CamHandle value) -> value) TsEncode.value


micHandle : Encoder Mic
micHandle =
    TsEncode.map (\(MicHandle value) -> value) TsEncode.value


tabHandle : Encoder Tab
tabHandle =
    TsEncode.map (\(TabHandle value) -> value) TsEncode.value


peerHandle : Encoder Peer
peerHandle =
    TsEncode.map (\(PeerHandle value) -> value) TsEncode.value


folderHandle : Encoder Folder
folderHandle =
    TsEncode.map (\(FolderHandle value) -> value) TsEncode.value


fileHandle : Encoder File
fileHandle =
    TsEncode.map (\(FileHandle value) -> value) TsEncode.value


audio : Encoder { offset : Int, audio : Mic }
audio =
    TsEncode.object
        [ TsEncode.required "offset" .offset TsEncode.int
        , TsEncode.required "audio" .audio micHandle
        ]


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
        [ ( "AcquireGpuOk", TsDecode.map (\gpu -> AcquireGpuOk { gpu = gpu }) (TsDecode.field "gpu" (TsDecode.map GpuHandle TsDecode.value)) )
        , ( "AcquireGpuErr", TsDecode.map (\error -> AcquireGpuErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "CompileShaderOk", TsDecode.map2 (\pipeline code -> CompileShaderOk { pipeline = pipeline, code = code }) (TsDecode.field "pipeline" (TsDecode.map PipelineHandle TsDecode.value)) (TsDecode.field "code" TsDecode.string) )
        , ( "CompileShaderErr", TsDecode.map3 (\code error faults -> CompileShaderErr { code = code, error = error, faults = faults }) (TsDecode.field "code" TsDecode.string) (TsDecode.field "error" TsDecode.string) (TsDecode.field "faults" (TsDecode.list fault)) )
        , ( "GpuLost", TsDecode.map (\error -> GpuLost { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "CaptureOk", TsDecode.map (\image -> CaptureOk { image = image }) (TsDecode.field "image" TsDecode.string) )
        , ( "CaptureErr", TsDecode.map (\error -> CaptureErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "ListDevicesOk", TsDecode.map3 (\found turn devices -> ListDevicesOk { kind = found, order = turn, devices = devices }) (TsDecode.field "kind" kind) (TsDecode.field "order" order) (TsDecode.field "devices" (TsDecode.list entry)) )
        , ( "ListDevicesErr", TsDecode.map2 (\found error -> ListDevicesErr { kind = found, error = error }) (TsDecode.field "kind" kind) (TsDecode.field "error" TsDecode.string) )
        , ( "AcquireCamOk", TsDecode.map2 (\device cam -> AcquireCamOk { device = device, cam = cam }) (TsDecode.field "device" TsDecode.string) (TsDecode.field "cam" (TsDecode.map CamHandle TsDecode.value)) )
        , ( "AcquireCamErr", TsDecode.map2 (\device error -> AcquireCamErr { device = device, error = error }) (TsDecode.field "device" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "CamLost", TsDecode.map (\device -> CamLost { device = device }) (TsDecode.field "device" TsDecode.string) )
        , ( "AcquireMicOk", TsDecode.map2 (\device mic -> AcquireMicOk { device = device, mic = mic }) (TsDecode.field "device" TsDecode.string) (TsDecode.field "mic" (TsDecode.map MicHandle TsDecode.value)) )
        , ( "AcquireMicErr", TsDecode.map2 (\device error -> AcquireMicErr { device = device, error = error }) (TsDecode.field "device" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "MicLost", TsDecode.map (\device -> MicLost { device = device }) (TsDecode.field "device" TsDecode.string) )
        , ( "AcquireTabOk"
          , TsDecode.map2 (\tab audible -> AcquireTabOk { tab = tab, audio = audible })
                (TsDecode.field "tab" (TsDecode.map TabHandle TsDecode.value))
                (TsDecode.field "audio"
                    (TsDecode.map
                        (\heard ->
                            if heard then
                                Audible

                            else
                                Silent
                        )
                        TsDecode.bool
                    )
                )
          )
        , ( "AcquireTabErr", TsDecode.map (\error -> AcquireTabErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "TabLost", TsDecode.succeed TabLost )
        , ( "ReadLocalStorageOk", TsDecode.map2 (\key value -> ReadLocalStorageOk { key = key, value = value }) (TsDecode.field "key" TsDecode.string) (TsDecode.field "value" (TsDecode.nullable TsDecode.string)) )
        , ( "ReadLocalStorageErr", TsDecode.map2 (\key error -> ReadLocalStorageErr { key = key, error = error }) (TsDecode.field "key" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "WriteLocalStorageOk", TsDecode.map (\key -> WriteLocalStorageOk { key = key }) (TsDecode.field "key" TsDecode.string) )
        , ( "WriteLocalStorageErr", TsDecode.map2 (\key error -> WriteLocalStorageErr { key = key, error = error }) (TsDecode.field "key" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "CopyOk", TsDecode.succeed CopyOk )
        , ( "CopyErr", TsDecode.map (\error -> CopyErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "ReplaceTextOk", TsDecode.succeed ReplaceTextOk )
        , ( "ReplaceTextErr", TsDecode.map (\error -> ReplaceTextErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "AcquireRemoteOk", TsDecode.map2 (\code peer -> Remote (AcquireRemoteOk { code = code, peer = peer })) (TsDecode.field "code" TsDecode.string) (TsDecode.field "peer" (TsDecode.map PeerHandle TsDecode.value)) )
        , ( "AcquireRemoteErr", TsDecode.map2 (\code error -> Remote (AcquireRemoteErr { code = code, error = error })) (TsDecode.field "code" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "RemoteReceived", TsDecode.map (\text -> Remote (RemoteReceived { text = text })) (TsDecode.field "text" TsDecode.string) )
        , ( "RemoteLost", TsDecode.map (\code -> Remote (RemoteLost { code = code })) (TsDecode.field "code" TsDecode.string) )
        , ( "AcquireRemoteCamOk", TsDecode.succeed (Remote AcquireRemoteCamOk) )
        , ( "AcquireRemoteCamErr", TsDecode.map (\error -> Remote (AcquireRemoteCamErr { error = error })) (TsDecode.field "error" TsDecode.string) )
        , ( "AcquireFolderOk", TsDecode.map2 (\folder name -> AcquireFolderOk { folder = folder, name = name }) (TsDecode.field "folder" (TsDecode.map FolderHandle TsDecode.value)) (TsDecode.field "name" TsDecode.string) )
        , ( "AcquireFolderErr", TsDecode.map (\cause -> AcquireFolderErr { cause = cause }) (TsDecode.field "cause" picker) )
        , ( "RecallFolderOk", TsDecode.map2 (\folder name -> RecallFolderOk { folder = folder, name = name }) (TsDecode.field "folder" (TsDecode.map FolderHandle TsDecode.value)) (TsDecode.field "name" TsDecode.string) )
        , ( "RecallFolderErr", TsDecode.map (\cause -> RecallFolderErr { cause = cause }) (TsDecode.field "cause" recall) )
        , ( "ListFolderOk", TsDecode.map2 (\name files -> ListFolderOk { name = name, files = files }) (TsDecode.field "name" TsDecode.string) (TsDecode.field "files" (TsDecode.list TsDecode.string)) )
        , ( "ListFolderErr", TsDecode.map2 (\name cause -> ListFolderErr { name = name, cause = cause }) (TsDecode.field "name" TsDecode.string) (TsDecode.field "cause" access) )
        , ( "ReadFileOk", TsDecode.map3 (\file name text -> ReadFileOk { file = file, name = name, text = text }) (TsDecode.field "file" (TsDecode.map FileHandle TsDecode.value)) (TsDecode.field "name" TsDecode.string) (TsDecode.field "text" TsDecode.string) )
        , ( "ReadFileErr", TsDecode.map2 (\name error -> ReadFileErr { name = name, error = error }) (TsDecode.field "name" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "WriteFileOk", TsDecode.map (\name -> WriteFileOk { name = name }) (TsDecode.field "name" TsDecode.string) )
        , ( "WriteFileErr", TsDecode.map2 (\name error -> WriteFileErr { name = name, error = error }) (TsDecode.field "name" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "SaveFileOk", TsDecode.map3 (\file name inside -> SaveFileOk { file = file, name = name, inside = inside }) (TsDecode.field "file" (TsDecode.map FileHandle TsDecode.value)) (TsDecode.field "name" TsDecode.string) (TsDecode.field "inside" TsDecode.bool) )
        , ( "SaveFileErr", TsDecode.map (\cause -> SaveFileErr { cause = cause }) (TsDecode.field "cause" picker) )
        , ( "RecallFileOk", TsDecode.map3 (\file name text -> RecallFileOk { file = file, name = name, text = text }) (TsDecode.field "file" (TsDecode.map FileHandle TsDecode.value)) (TsDecode.field "name" TsDecode.string) (TsDecode.field "text" TsDecode.string) )
        , ( "RecallFileErr", TsDecode.map (\cause -> RecallFileErr { cause = cause }) (TsDecode.field "cause" reopen) )
        ]


picker : Decoder Picker
picker =
    TsDecode.discriminatedUnion "tag"
        [ ( "Cancelled", TsDecode.succeed Cancelled )
        , ( "PickerFailed", TsDecode.map PickerFailed (TsDecode.field "error" TsDecode.string) )
        ]


access : Decoder Access
access =
    TsDecode.discriminatedUnion "tag"
        [ ( "Denied", TsDecode.succeed Denied )
        , ( "AccessFailed", TsDecode.map AccessFailed (TsDecode.field "error" TsDecode.string) )
        ]


recall : Decoder Recall
recall =
    TsDecode.discriminatedUnion "tag"
        [ ( "Forgotten", TsDecode.succeed Forgotten )
        , ( "RecallFailed", TsDecode.map RecallFailed (TsDecode.field "error" TsDecode.string) )
        ]


reopen : Decoder Reopen
reopen =
    TsDecode.discriminatedUnion "tag"
        [ ( "Unremembered", TsDecode.succeed Unremembered )
        , ( "Ungranted", TsDecode.map Ungranted (TsDecode.field "name" TsDecode.string) )
        , ( "Unreadable", TsDecode.map2 (\name error -> Unreadable { name = name, error = error }) (TsDecode.field "name" TsDecode.string) (TsDecode.field "error" TsDecode.string) )
        , ( "ReopenFailed", TsDecode.map ReopenFailed (TsDecode.field "error" TsDecode.string) )
        ]


kind : Decoder Kind
kind =
    TsDecode.oneOf
        [ TsDecode.literal Cam (Json.Encode.string "Cam")
        , TsDecode.literal Mic (Json.Encode.string "Mic")
        ]


order : Decoder Order
order =
    TsDecode.oneOf
        [ TsDecode.literal Next (Json.Encode.string "Next")
        , TsDecode.literal Previous (Json.Encode.string "Previous")
        ]


entry : Decoder { id : String, label : String }
entry =
    TsDecode.map2 (\id label -> { id = id, label = label })
        (TsDecode.field "id" TsDecode.string)
        (TsDecode.field "label" TsDecode.string)


fault : Decoder Fault
fault =
    TsDecode.map3 (\line start end -> { line = line, start = start, end = end })
        (TsDecode.field "line" TsDecode.int)
        (TsDecode.field "start" TsDecode.int)
        (TsDecode.field "end" TsDecode.int)


flags : Decoder Flags
flags =
    TsDecode.map Flags
        (TsDecode.field "platform"
            (TsDecode.oneOf
                [ TsDecode.literal Mac (Json.Encode.string "Mac")
                , TsDecode.literal Other (Json.Encode.string "Other")
                ]
            )
        )
