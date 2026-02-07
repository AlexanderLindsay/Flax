module Flax.Raylib

open System.Numerics
open Raylib_cs
open Flax.Attributes
open Flax.RenderCommands
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement

let fromCBool cbool : bool =
    CBool.op_Implicit cbool

let vector2 x y = 
    Vector2 (x, y)

let rectangle position size=
    Raylib_cs.Rectangle (position, size)

let color (color: Color) = 
    Raylib_cs.Color (color.R, color.G, color.B, color.A)

let renderFlax renderCommand =
    let box = renderCommand.BoundingBox
    let position = vector2 box.X box.Y
    let size = vector2 box.Width box.Height

    match renderCommand.RenderType with
    | Rectangle data ->
        let rectangle = rectangle position size
        let color = color data.BackgroundColor

        Raylib.DrawRectangleRec (rectangle, color) 
    | Text data ->
        let font = Raylib.GetFontDefault()
        Raylib.DrawTextEx (font, data.Text, position,
            10f, 1f, color data.TextColor)

let runRayLib () =
    Raylib.InitWindow (1000, 400, "Hello World")

    let ec = ElementContext (fun fontId s -> 
        let font = Raylib.GetFontDefault()
        let dim = Raylib.MeasureTextEx(font, s, 10f, 1f)
        let x = if s = " " then dim.X + 2f else dim.X
        fontDim x dim.Y
    )

    flax [
        attrs.backgroundColor Colors.Black
        attrs.layout [ 
                Padding { Left = 10us; Top = 10us; Right = 10us; Bottom = 10us}
                Gap 10us
            ];
    ] {
        flax [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.layout [ 
                size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 200f)
                }
            ];
        ]
        flax [ 
            attrs.backgroundColor Colors.Red; 
            attrs.layout [ 
                size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 350f)
                }
            ];
        ]
        flaxText [
            attrs.fontColor Colors.White
        ] "Hello World! moremoremoretexttexttext extra text more text more text, more text, hello"
    }
    |> build ec

    let elements = ec.Close ()
    let commands = 
        elements
        |> buildRenderCommands (0f,0f)

    while Raylib.WindowShouldClose () |> fromCBool |> not do
        Raylib.BeginDrawing ()
        Raylib.ClearBackground (Color.White)

        commands 
        |> List.iter renderFlax

        Raylib.EndDrawing ()
    
    Raylib.CloseWindow ()

[<EntryPoint>]
let main args =
    runRayLib ()
    0