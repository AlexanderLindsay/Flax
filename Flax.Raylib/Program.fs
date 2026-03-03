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

type ModalState
    = Open
    | Closed

type Model =
    {
        SquareColor: string
        ModalState: ModalState
    }

type Message
    = ChangeSquareColor
    | OpenModal
    | CloseModal

let drawBorder startPos endPos (borderSide: BorderSide option) =
    borderSide
    |> Option.iter (fun side ->
        Raylib.DrawLineEx(startPos, endPos, side.Width, color side.Color)
    )

let drawBorders box border =
    let leftWidth = 
        border.Left
        |> Option.map (fun l -> l.Width / 2f)
        |> Option.defaultValue 0f

    let topWidth = 
        border.Top
        |> Option.map (fun l -> l.Width / 2f)
        |> Option.defaultValue 0f

    let rightWidth = 
        border.Right
        |> Option.map (fun l -> l.Width / 2f)
        |> Option.defaultValue 0f

    let bottomWidth = 
        border.Bottom
        |> Option.map (fun l -> l.Width / 2f)
        |> Option.defaultValue 0f

    let topLeft = vector2 (box.X - leftWidth) (box.Y - topWidth)
    let topRight = vector2 (box.X + box.Width + rightWidth) (box.Y - topWidth)
    let bottomLeft = vector2 (box.X - leftWidth) (box.Y + box.Height + bottomWidth)
    let bottomRight = vector2 (box.X + box.Width + rightWidth) (box.Y + box.Height + bottomWidth)

    drawBorder topLeft bottomLeft border.Left
    drawBorder topRight bottomRight border.Right
    drawBorder topLeft topRight border.Top
    drawBorder bottomLeft bottomRight border.Bottom

let renderFlax isDebug storedFonts renderCommand =
    let box = renderCommand.BoundingBox
    let position = vector2 box.X box.Y
    let size = vector2 box.Width box.Height

    match renderCommand.RenderType with
    | Rectangle data ->
        let rectangle = rectangle position size
        let color = color data.BackgroundColor

        Raylib.DrawRectangleRec (rectangle, color) 
        drawBorders box data.Borders
    | Text data ->
        let font = getFont data.FontId storedFonts
        Raylib.DrawTextEx (font.Font, data.Text, position,
            font.Size, font.Spacing, color data.TextColor)
    
    if isDebug then Raylib.DrawRectangleLinesEx (rectangle position size, 1f, Color.Black)

let buildFlax model (dispatch: Message -> PointerState -> unit ) =
    let sq =
        match model.SquareColor with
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
                ChildAlignmentY LayoutAlignmentY.Center
            ];
        ] {
            flaxText [
                attrs.fontColor Colors.White
            ] "Here is some text in a fixed sized box! lots of text, lots of text, lots of text"
            flaxText [
                attrs.fontColor Colors.White
            ] "more text more text, here is a bunch more text"
            flax [
                attrs.backgroundColor Colors.Red;
                attrs.layout [ 
                    size { 
                        Width (fixedSize 20f)
                        Height (fixedSize 20f)
                    }
                ];
            ]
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
                ChildAlignmentX LayoutAlignmentX.Center
            ];
            attrs.onHoverStyles [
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
                attrs.onHoverStyles [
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
                attrs.onHover <| dispatch ChangeSquareColor;
            ]
            flax [ 
                attrs.backgroundColor Colors.White; 
                attrs.layout [ 
                    size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.borders [
                    attrs.borderLeft 1us Colors.Black;
                    attrs.borderRight 2us Colors.Black;
                    attrs.borderTop 3us Colors.Black;
                    attrs.borderBottom 4us Colors.Black;
                ];
                match model.ModalState with
                | Closed ->
                    attrs.onHover <| dispatch OpenModal
                | Open ->
                    attrs.onHover <| dispatch CloseModal
            ]
            flaxText [
                attrs.fontColor Colors.White
            ] "some text"
        }

        flax [
            attrs.layout [
                Direction TopToBottom
            ]
        ] {
            flaxText [
                attrs.fontColor Colors.White
            ] "Hello World! moremoremoretexttexttext extra text more text more text, more text, hello"

            flaxText [
                attrs.fontColor Colors.White
            ] <| sprintf "Modal State: %O" model.ModalState
        }

        match model.ModalState with
        | Closed -> empty
        | Open ->
            flax [
                attrs.layout [
                    size {
                        Width (percent 1f)
                        Height (percent 1f)
                    }
                ]
                attrs.backgroundColor <| Colors.Custom 20 20 20 100
                attrs.floating [
                    AttachTo Root;
                    CaptureMode Capture;
                ]
                attrs.onHover <| dispatch CloseModal
            ]
            flax [
                attrs.backgroundColor Colors.Pink
                attrs.layout [
                    size { 
                        Width (fixedSize 250f)
                        Height (fixedSize 250f)
                    }
                ]
                attrs.floating [
                    Offset <| Vector2 (75f, 25f)
                    AttachTo Root;
                    CaptureMode Capture;
                    ZIndex 1s;
                ]
            ] {
                flaxText [
                    attrs.fontColor Colors.White
                ] "Modal Text Test"
            }
    }

let buildButtonState current previous =
    match previous with
    | None ->
        if current then PressedThisFrame else Released
    | Some p ->
        match (current, p) with
        | (true, PressedThisFrame) -> Pressed
        | (true, Pressed) -> Pressed
        | (true, Released) -> PressedThisFrame
        | (true, ReleasedThisFrame) -> PressedThisFrame
        | (false, Pressed) -> ReleasedThisFrame
        | (false, PressedThisFrame) -> ReleasedThisFrame
        | (false, ReleasedThisFrame) -> Released
        | (false, Released) -> Released

let buildPointerState previous =
    let posVec = Raylib.GetMousePosition()
    let position = new Vector2(posVec.X, posVec.Y)

    let isLeftDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Left)
        |> fromCBool
    let isRightDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Right)
        |> fromCBool

    let leftState =
        previous
        |> Option.map (fun p -> p.LeftButtonState)
        |> buildButtonState isLeftDown
    let rightState =
        previous
        |> Option.map (fun p -> p.RightButtonState)
        |> buildButtonState isRightDown 
    
    {
        Position = position;
        LeftButtonState = leftState;
        RightButtonState = rightState;
    }

let handleMessage state message =
    match message with
    | ChangeSquareColor ->
        match state.SquareColor with
        | "white" -> { state with SquareColor = "blue" }
        | "blue" -> { state with SquareColor = "white" }
        | _ -> { state with SquareColor = "white" } 
    | OpenModal ->
        { state with ModalState = Open }
    | CloseModal ->
        { state with ModalState = Closed }

let runRayLib () =
    Raylib.InitWindow (1000, 400, "Hello World")

    let defaultFont = bundleFont (Raylib.GetFontDefault()) 10f 1f
    let storedFonts = 
        buildFontStore defaultFont
        |> storeFont "default" defaultFont

    let mutable currentPointerState = buildPointerState None

    let ec = ElementContext ((fun fontId s -> 
        let font = getFont fontId storedFonts
        let dim = Raylib.MeasureTextEx(font.Font, s, font.Size, font.Spacing)
        fontDim dim.X dim.Y
    ), currentPointerState)

    let mutable state = 
        { 
            SquareColor = "white";
            ModalState = Closed;
        }

    while Raylib.WindowShouldClose () |> fromCBool |> not do
        Raylib.BeginDrawing ()
        Raylib.ClearBackground (Color.White)
    
        currentPointerState <- buildPointerState (Some currentPointerState)

        ec.SetPointerState currentPointerState

        buildFlax state (fun message ps ->
            match ps.LeftButtonState with
            | PressedThisFrame ->
                state <- handleMessage state message
            | _ -> ()
        )
        |> build ec (0f, 0f)
        |> List.iter (renderFlax false storedFonts)

        Raylib.EndDrawing ()
    
    Raylib.CloseWindow ()

[<EntryPoint>]
let main args =
    runRayLib ()
    0