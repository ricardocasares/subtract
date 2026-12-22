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
                        [ { offset = 0, scalar = Uniform.F32, count = 2, source = Uniform.Feed Uniform.Resolution }
                        , { offset = 8, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.Time }
                        , { offset = 16, scalar = Uniform.U32, count = 2, source = Uniform.Feed Uniform.Mouse }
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
                    |> Expect.equal [ { offset = 32, scalar = Uniform.U32, count = 2, source = Uniform.Feed Uniform.Mouse } ]
        , test "fields after an unsupported type are not bound" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  time: f32, // @time
  view: mat4x4f,
  mouse: vec2u, // @mouse
}
"""
                    |> Expect.equal [ { offset = 0, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.Time } ]
        , test "binds audio sources" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  volume: f32, // @mic.volume
  bands: vec3f, // @mic.bands
  level: f32, // @tab.volume
  tones: vec3f, // @tab.bands
  count: f32, // @bpm
  phase: f32, // @beat
}
"""
                    |> Expect.equal
                        [ { offset = 0, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.MicVolume }
                        , { offset = 16, scalar = Uniform.F32, count = 3, source = Uniform.Feed Uniform.MicBands }
                        , { offset = 28, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.TabVolume }
                        , { offset = 32, scalar = Uniform.F32, count = 3, source = Uniform.Feed Uniform.TabBands }
                        , { offset = 44, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.Bpm }
                        , { offset = 48, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.Beat }
                        ]
        , test "bands on a field too small for them are not bound" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  bands: vec2f, // @mic.bands
  tones: f32, // @tab.bands
  volume: f32, // @mic.volume
}
"""
                    |> Expect.equal [ { offset = 12, scalar = Uniform.F32, count = 1, source = Uniform.Feed Uniform.MicVolume } ]
        , test "binds annotated resources to their binding" <|
            \_ ->
                Uniform.bindings """@group(0) @binding(0) var<uniform> u: Uniforms;
@group(0) @binding(1) var front: texture_external; // @cam.frame
@group(0) @binding(3) var back: texture_external;  // @cam.frame
@group(0) @binding(2) var bilinear: sampler;       // @sampler
@group(0) @binding(4) var other: sampler;
@group(0) @binding(5) var screen: texture_external; // @tab.frame
@group(0) @binding(7) var phone: texture_external; // @remote.frame
@group(0) @binding(8) var heard: texture_2d<f32>; // @mic.spectrum
@group(0) @binding(9) var played: texture_2d<f32>; // @tab.spectrum
"""
                    |> Expect.equal
                        [ { binding = 1, resource = Uniform.CamFrame }
                        , { binding = 3, resource = Uniform.CamFrame }
                        , { binding = 2, resource = Uniform.Sampler }
                        , { binding = 5, resource = Uniform.TabFrame }
                        , { binding = 7, resource = Uniform.RemoteFrame }
                        , { binding = 8, resource = Uniform.MicSpectrum }
                        , { binding = 9, resource = Uniform.TabSpectrum }
                        ]
        , test "annotations outside a struct are ignored" <|
            \_ ->
                Uniform.parse """fn f(
  mouse: vec2u, // @mouse
) {}
"""
                    |> Expect.equal []
        , test "binds the switches 0 to 4" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  strobe: f32, // @toggle.0
  mirror: u32, // @toggle.4
  five: f32, // @toggle.5
  sign: f32, // @toggle.-
  old: f32, // @1
}
"""
                    |> Expect.equal
                        [ { offset = 0, scalar = Uniform.F32, count = 1, source = Uniform.Control (Uniform.Switch 0) }
                        , { offset = 4, scalar = Uniform.U32, count = 1, source = Uniform.Control (Uniform.Switch 4) }
                        ]
        , test "binds the two fingers on the remote's pad and its sliders 0 to 4" <|
            \_ ->
                Uniform.parse """struct Uniforms {
  finger: vec2f, // @pad.0
  held: vec3f, // @pad.1
  short: f32, // @pad.0
  none: vec2f, // @pad.2
  other: vec2f, // @padA0
  level: f32, // @slider.0
  depth: f32, // @slider.4
  five: f32, // @slider.5
  old: f32, // @slider0
}
"""
                    |> Expect.equal
                        [ { offset = 0, scalar = Uniform.F32, count = 2, source = Uniform.Control (Uniform.Pad 0) }
                        , { offset = 16, scalar = Uniform.F32, count = 3, source = Uniform.Control (Uniform.Pad 1) }
                        , { offset = 48, scalar = Uniform.F32, count = 1, source = Uniform.Control (Uniform.Slider 0) }
                        , { offset = 52, scalar = Uniform.F32, count = 1, source = Uniform.Control (Uniform.Slider 4) }
                        ]
        ]
