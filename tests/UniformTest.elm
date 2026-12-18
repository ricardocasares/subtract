module UniformTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Uniform


suite : Test
suite =
    describe "Uniform.parse"
        [ test "binds annotated fields at their WGSL offsets" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  resolution: vec2f, // @resolution
  time: f32, // @time
  mouse: vec2u // @mouse
}
"""
                    |> Expect.equal
                        [ { offset = 0, scalar = Uniform.F32, count = 2, source = Uniform.Resolution }
                        , { offset = 8, scalar = Uniform.F32, count = 1, source = Uniform.Time }
                        , { offset = 16, scalar = Uniform.U32, count = 2, source = Uniform.Mouse }
                        ]
        , test "fields without annotation still take space" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  a: f32,
  color: vec3<f32>,
  b: i32,
  mouse: vec2<u32>, // @mouse cursor
}
"""
                    |> Expect.equal [ { offset = 32, scalar = Uniform.U32, count = 2, source = Uniform.Mouse } ]
        , test "fields after an unsupported type are not bound" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  time: f32, // @time
  view: mat4x4f,
  mouse: vec2u, // @mouse
}
"""
                    |> Expect.equal [ { offset = 0, scalar = Uniform.F32, count = 1, source = Uniform.Time } ]
        , test "binds audio sources" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  volume: f32, // @volume
  bands: vec3f, // @bands
}
"""
                    |> Expect.equal
                        [ { offset = 0, scalar = Uniform.F32, count = 1, source = Uniform.Volume }
                        , { offset = 16, scalar = Uniform.F32, count = 3, source = Uniform.Bands }
                        ]
        , test "binds annotated resources to their binding" <|
            \_ ->
                Uniform.bindings """@group(0) @binding(0) var<uniform> u: Uniforms;
@group(0) @binding(1) var front: texture_external; // @cam
@group(0) @binding(3) var back: texture_external;  // @cam
@group(0) @binding(2) var bilinear: sampler;       // @sampler
@group(0) @binding(4) var other: sampler;
"""
                    |> Expect.equal
                        [ { binding = 1, resource = Uniform.Cam }
                        , { binding = 3, resource = Uniform.Cam }
                        , { binding = 2, resource = Uniform.Sampler }
                        ]
        , test "annotations outside a struct are ignored" <|
            \_ ->
                Uniform.parse """fn f(
  mouse: vec2u, // @mouse
) {}
"""
                    |> Expect.equal []
        ]
