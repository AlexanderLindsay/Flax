module Flax.Raylib

open System.Numerics
open Raylib_cs
open Flax.Attributes
open Flax.RenderCommands
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement

type StoredFont = {
    Font: Raylib_cs.Font
    Size: float32
    Spacing: float32
}

type FontStore = {
    Fonts: Map<string, StoredFont>
    DefaultFont: StoredFont
}

let bundleFont font size spacing =
    {
        Font = font
        Size = size
        Spacing = spacing
    }

let buildFontStore defaultFont =
    {
        Fonts = Map.empty
        DefaultFont = defaultFont
    }

let storeFont id font store =
    let fonts = 
        store.Fonts
        |> Map.add id font
    
    { store with Fonts = fonts }

let getFont id store =
    store.Fonts
    |> Map.tryFind id
    |> Option.defaultValue store.DefaultFont

let fromCBool cbool : bool =
    CBool.op_Implicit cbool

let vector2 x y = 
    Vector2 (x, y)

let rectangle position size=
    Raylib_cs.Rectangle (position, size)

let color (color: Color) = 
    Raylib_cs.Color (color.R, color.G, color.B, color.A)

let renderFlax isDebug storedFonts renderCommand =
    let box = renderCommand.BoundingBox
    let position = vector2 box.X box.Y
    let size = vector2 box.Width box.Height

    match renderCommand.RenderType with
    | Rectangle data ->
        let rectangle = rectangle position size
        let color = color data.BackgroundColor

        Raylib.DrawRectangleRec (rectangle, color) 
    | Text data ->
        let font = getFont data.FontId storedFonts
        Raylib.DrawTextEx (font.Font, data.Text, position,
            font.Size, font.Spacing, color data.TextColor)
    
    if isDebug then Raylib.DrawRectangleLinesEx (rectangle position size, 1f, Color.Black)

let buildFlax squareColor (changeColor: unit -> unit) =
    let sq =
        match squareColor with
        | "white" -> Colors.White
        | "blue" -> Colors.Blue
        | _ -> Colors.White

    flax [
        attrs.backgroundColor Colors.Gray
        attrs.layout [ 
                Padding { Left = 10us; Top = 10us; Right = 10us; Bottom = 10us}
                Gap 10us
            ];
    ] {
        flax [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.layout [ 
                Padding { Left = 10us; Top = 10us; Right = 10us; Bottom = 10us}
                Gap 5us
                size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 200f)
                }
            ];
        ] {
            flaxText [
                attrs.fontColor Colors.White
            ] "Here is some text in a fixed sized box! lots of text, lots of text, lots of text"
            flaxText [
                attrs.fontColor Colors.White
            ] "more text more text, here is a bunch more text"
        }
        flax [ 
            attrs.backgroundColor Colors.Red; 
            attrs.layout [ 
                Direction TopToBottom
                Padding { Left = 10us; Top = 10us; Right = 10us; Bottom = 10us}
                Gap 10us
                size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 350f)
                }
            ];
            attrs.onHover [
                attrs.layout [ 
                    Padding { Left = 20us; Top = 20us; Right = 20us; Bottom = 20us}
                ];
            ]
        ] {
            flax [ 
                attrs.backgroundColor Colors.White; 
                attrs.layout [ 
                    size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.onHover [
                    attrs.backgroundColor Colors.Pink;
                    attrs.layout [
                        size { 
                            Width (fixedSize 75f)
                            Height (fixedSize 75f)
                        }
                    ]
                ]
            ]
            flax [ 
                attrs.backgroundColor sq; 
                attrs.layout [ 
                    size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.onClick changeColor;
            ]
            flax [ 
                attrs.backgroundColor Colors.White; 
                attrs.layout [ 
                    size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
            ]
            flaxText [
                attrs.fontColor Colors.White
            ] "some text"
        }
        flaxText [
            attrs.fontColor Colors.White
        ] "Hello World! moremoremoretexttexttext extra text more text more text, more text, hello"
    }

let runRayLib () =
    Raylib.InitWindow (1000, 400, "Hello World")

    let defaultFont = bundleFont (Raylib.GetFontDefault()) 10f 1f
    let storedFonts = 
        buildFontStore defaultFont
        |> storeFont "default" defaultFont

    let imp = Raylib.GetMousePosition()
    let initialMouseState = {
        Position = { X = imp.X; Y = imp.Y }
        LeftClicked = false;
    }

    let ec = ElementContext ((fun fontId s -> 
        let font = getFont fontId storedFonts
        let dim = Raylib.MeasureTextEx(font.Font, s, font.Size, font.Spacing)
        fontDim dim.X dim.Y
    ), initialMouseState)

    let mutable squareColor = "white"
    let mutable priorLeftMouseButtonState = false

    while Raylib.WindowShouldClose () |> fromCBool |> not do
        Raylib.BeginDrawing ()
        Raylib.ClearBackground (Color.White)
    
        let mp = Raylib.GetMousePosition()
        let leftMouseButtonState = 
            Raylib.IsMouseButtonPressed(Raylib_cs.MouseButton.Left)
            |> fromCBool
        let isLeftClicked = leftMouseButtonState && not priorLeftMouseButtonState
        priorLeftMouseButtonState <- leftMouseButtonState
        let mouseState = {
            Position = { X = mp.X; Y = mp.Y }
            LeftClicked = isLeftClicked
        }
        ec.SetMouseState mouseState

        buildFlax squareColor (fun () ->
            match squareColor with
            | "white" -> squareColor <- "blue"
            | "blue" -> squareColor <- "white"
            | _ -> squareColor <- "white"
        )
        |> build ec (0f, 0f)
        |> List.iter (renderFlax false storedFonts)

        Raylib.EndDrawing ()
    
    Raylib.CloseWindow ()

[<EntryPoint>]
let main args =
    runRayLib ()
    0