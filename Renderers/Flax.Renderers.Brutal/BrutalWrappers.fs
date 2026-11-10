namespace Flax.Renderers.Brutal

open System
open Brutal.Numerics
open Brutal.OpenGlApi

module Wrappers =
    open Flax.Attributes.Models

    let i2 x y = 
        new int2(x,y)

    let f2 x y =
        new float2(x, y)

    let f3 x y z =
        new float3(x, y, z)

    let f4 x y z w =
        new float4(x, y, z, w)
    
    let utf8 (str: string) =
        let bytes = System.Text.Encoding.UTF8.GetBytes (str)
        new ReadOnlySpan<byte> (bytes)

    let uniformi (name: string) (value: int) (program: GlProgram) =
        let bytes = utf8 name
        program.Uniform(bytes, value)
        program
    
    let uniformf2 (name: string) (value: float2) (program: GlProgram) =
        let bytes = utf8 name
        program.Uniform(bytes, value)
        program

    let uniformi2 (name: string) (value: int2) (program: GlProgram) =
        let bytes = utf8 name
        program.Uniform(bytes, value)
        program
    
    let colorIntToFloat i =
        float32 i / 255f

    let floatColor (color: Flax.ColorModule.Color) =
        let r = color.R |> colorIntToFloat
        let g = color.G |> colorIntToFloat
        let b = color.B |> colorIntToFloat
        let a = color.A |> colorIntToFloat

        f4 r g b a
    
    let floatBorders (borders: BorderData) =
        let left = float32 borders.LeftBorder
        let right = float32 borders.RightBorder
        let top = float32 borders.TopBorder
        let bottom = float32 borders.BottomBorder

        f4 left right top bottom
    
    let span<'t> (array: 't array) = 
        new ReadOnlySpan<'t>(array)