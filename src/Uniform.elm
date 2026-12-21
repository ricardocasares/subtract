module Uniform exposing (Binding, Resource(..), Scalar(..), Source(..), Uniform, bindings, parse)


type alias Uniform =
    { offset : Int
    , scalar : Scalar
    , count : Int
    , source : Source
    }


type Scalar
    = F32
    | I32
    | U32


type Source
    = Mouse
    | Resolution
    | Time
    | MicVolume
    | MicBands
    | TabVolume
    | TabBands
    | Bpm
    | Beat
    | Switch Int
    | Pad Int Int
    | Slider Int


type alias Binding =
    { binding : Int
    , resource : Resource
    }


type Resource
    = CamFrame
    | TabFrame
    | RemoteFrame
    | Sampler


bindings : String -> List Binding
bindings code =
    List.filterMap
        (\text ->
            case String.split "//" text of
                [] ->
                    Nothing

                declaration :: comment ->
                    Maybe.map2 Binding
                        (String.split "@binding(" declaration
                            |> List.drop 1
                            |> List.head
                            |> Maybe.andThen (String.split ")" >> List.head)
                            |> Maybe.andThen (String.trim >> String.toInt)
                        )
                        (List.head (List.filterMap resource (String.words (String.concat comment))))
        )
        (String.lines code)


resource : String -> Maybe Resource
resource word =
    if word == "@sampler" then
        Just Sampler

    else if word == "@cam.frame" then
        Just CamFrame

    else if word == "@tab.frame" then
        Just TabFrame

    else if word == "@remote.frame" then
        Just RemoteFrame

    else
        Nothing


parse : String -> List Uniform
parse code =
    String.lines code
        |> List.foldl line { offset = Nothing, uniforms = [] }
        |> .uniforms
        |> List.reverse


line : String -> { offset : Maybe Int, uniforms : List Uniform } -> { offset : Maybe Int, uniforms : List Uniform }
line text state =
    case String.split "//" text of
        [] ->
            state

        code :: comment ->
            let
                declaration =
                    String.trim code
            in
            if String.startsWith "struct" declaration then
                { state | offset = Just 0 }

            else if String.startsWith "}" declaration then
                { state | offset = Nothing }

            else
                case ( state.offset, String.split ":" declaration ) of
                    ( Just offset, [ _, kind ] ) ->
                        case shape (String.trim (String.replace "," "" kind)) of
                            Just { scalar, count, align } ->
                                let
                                    start =
                                        (offset + align - 1) // align * align
                                in
                                { offset = Just (start + count * 4)
                                , uniforms =
                                    case List.filter (\found -> count >= size found) (List.filterMap source (String.words (String.concat comment))) of
                                        found :: _ ->
                                            { offset = start, scalar = scalar, count = count, source = found } :: state.uniforms

                                        [] ->
                                            state.uniforms
                                }

                            Nothing ->
                                { state | offset = Nothing }

                    ( Just _, _ :: _ :: _ ) ->
                        { state | offset = Nothing }

                    _ ->
                        state


shape : String -> Maybe { scalar : Scalar, count : Int, align : Int }
shape kind =
    let
        vector =
            if String.startsWith "vec2" kind then
                { count = 2, align = 8, rest = String.dropLeft 4 kind }

            else if String.startsWith "vec3" kind then
                { count = 3, align = 16, rest = String.dropLeft 4 kind }

            else if String.startsWith "vec4" kind then
                { count = 4, align = 16, rest = String.dropLeft 4 kind }

            else
                { count = 1, align = 4, rest = kind }
    in
    Maybe.map (\scalar -> { scalar = scalar, count = vector.count, align = vector.align })
        (case String.filter (\char -> char /= '<' && char /= '>') vector.rest of
            "f" ->
                Just F32

            "f32" ->
                Just F32

            "i" ->
                Just I32

            "i32" ->
                Just I32

            "u" ->
                Just U32

            "u32" ->
                Just U32

            _ ->
                Nothing
        )


size : Source -> Int
size found =
    case found of
        Mouse ->
            1

        Resolution ->
            1

        Time ->
            1

        MicVolume ->
            1

        MicBands ->
            3

        TabVolume ->
            1

        TabBands ->
            3

        Bpm ->
            1

        Beat ->
            1

        Switch _ ->
            1

        Pad _ _ ->
            2

        Slider _ ->
            1


source : String -> Maybe Source
source word =
    case word of
        "@mouse" ->
            Just Mouse

        "@resolution" ->
            Just Resolution

        "@time" ->
            Just Time

        "@mic.volume" ->
            Just MicVolume

        "@mic.bands" ->
            Just MicBands

        "@tab.volume" ->
            Just TabVolume

        "@tab.bands" ->
            Just TabBands

        "@bpm" ->
            Just Bpm

        "@beat" ->
            Just Beat

        _ ->
            if String.startsWith "@pad" word then
                case String.toList (String.dropLeft 4 word) of
                    [ 'A', bank ] ->
                        Maybe.map (Pad 0) (slot 5 (String.fromChar bank))

                    [ 'B', bank ] ->
                        Maybe.map (Pad 1) (slot 5 (String.fromChar bank))

                    _ ->
                        Nothing

            else if String.startsWith "@slider" word then
                Maybe.map Slider (slot 10 (String.dropLeft 7 word))

            else if String.startsWith "@" word && String.length word == 2 then
                Maybe.map Switch (slot 10 (String.dropLeft 1 word))

            else
                Nothing


slot : Int -> String -> Maybe Int
slot count digits =
    if String.all Char.isDigit digits then
        String.toInt digits
            |> Maybe.andThen
                (\number ->
                    if number < count then
                        Just number

                    else
                        Nothing
                )

    else
        Nothing
