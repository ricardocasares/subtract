module WgslTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Wgsl


suite : Test
suite =
    describe "Wgsl.tokens"
        [ test "classifies the parts of a declaration" <|
            \_ ->
                Wgsl.tokens "@fragment fn main() -> vec4f { return vec4f(1.0); } // done"
                    |> Expect.equal
                        [ ( Wgsl.Attribute, "@fragment" )
                        , ( Wgsl.Plain, " " )
                        , ( Wgsl.Keyword, "fn" )
                        , ( Wgsl.Plain, " " )
                        , ( Wgsl.Call, "main" )
                        , ( Wgsl.Plain, "() -> " )
                        , ( Wgsl.Type, "vec4f" )
                        , ( Wgsl.Plain, " { " )
                        , ( Wgsl.Keyword, "return" )
                        , ( Wgsl.Plain, " " )
                        , ( Wgsl.Type, "vec4f" )
                        , ( Wgsl.Plain, "(" )
                        , ( Wgsl.Number, "1.0" )
                        , ( Wgsl.Plain, "); } " )
                        , ( Wgsl.Comment, "// done" )
                        ]
        , test "a keyword before a parenthesis is not a call" <|
            \_ ->
                Wgsl.tokens "if (x) {}"
                    |> Expect.equal [ ( Wgsl.Keyword, "if" ), ( Wgsl.Plain, " (x) {}" ) ]
        , test "identifiers that only start like a keyword or type stay plain" <|
            \_ ->
                Wgsl.tokens "let matrix = format;"
                    |> Expect.equal [ ( Wgsl.Keyword, "let" ), ( Wgsl.Plain, " matrix = format;" ) ]
        , test "number forms" <|
            \_ ->
                Wgsl.tokens "0x1F 2u 1.5f x2"
                    |> Expect.equal
                        [ ( Wgsl.Number, "0x1F" )
                        , ( Wgsl.Plain, " " )
                        , ( Wgsl.Number, "2u" )
                        , ( Wgsl.Plain, " " )
                        , ( Wgsl.Number, "1.5f" )
                        , ( Wgsl.Plain, " x2" )
                        ]
        , test "comments hide what is inside them" <|
            \_ ->
                Wgsl.tokens "a /* fn 1\n@x */ b // let 2\nc /* open"
                    |> Expect.equal
                        [ ( Wgsl.Plain, "a " )
                        , ( Wgsl.Comment, "/* fn 1\n@x */" )
                        , ( Wgsl.Plain, " b " )
                        , ( Wgsl.Comment, "// let 2" )
                        , ( Wgsl.Plain, "\nc " )
                        , ( Wgsl.Comment, "/* open" )
                        ]
        , test "the tokens add up to the code" <|
            \_ ->
                let
                    code =
                        "struct U {\n  time: f32, // @time\n}\n\n@group(0) @binding(0) var<uniform> u: U;\n"
                in
                Wgsl.tokens code
                    |> List.map Tuple.second
                    |> String.concat
                    |> Expect.equal code
        ]
