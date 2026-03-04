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

let drawBorder startPos endPos (borderSide: BorderSide) =
    if borderSide.BorderWidth > 0us && borderSide.BorderColor <> Colors.Transparent then
        Raylib.DrawLineEx(startPos, endPos, float32 borderSide.BorderWidth, color borderSide.BorderColor)

let drawBorders box border =
    let leftWidth = 
        border.LeftBorder.BorderWidth / 2us
        |> float32

    let topWidth = 
        border.TopBorder.BorderWidth / 2us
        |> float32

    let rightWidth = 
        border.RightBorder.BorderWidth / 2us
        |> float32

    let bottomWidth = 
        border.BottomBorder.BorderWidth / 2us
        |> float32

    let topLeft = vector2 (box.X - leftWidth) (box.Y - topWidth)
    let topRight = vector2 (box.X + box.Width + rightWidth) (box.Y - topWidth)
    let bottomLeft = vector2 (box.X - leftWidth) (box.Y + box.Height + bottomWidth)
    let bottomRight = vector2 (box.X + box.Width + rightWidth) (box.Y + box.Height + bottomWidth)

    drawBorder topLeft bottomLeft border.LeftBorder
    drawBorder topRight bottomRight border.RightBorder
    drawBorder topLeft topRight border.TopBorder
    drawBorder bottomLeft bottomRight border.BottomBorder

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
                attrs.pad {
                    All 10us
                }
                Gap 10us
            ];
    ] {
        flax [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.layout [ 
                attrs.pad {
                    All 10us
                }
                Gap 5us
                attrs.size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 200f)
                }
                attrs.alignY CenterY
                attrs.alignX Right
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
                    attrs.size { 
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
                attrs.pad {
                    All 10us
                }
                Gap 10us
                attrs.size { 
                    Width (fixedSize 200f)
                    Height (fixedSize 350f)
                }
                attrs.alignX CenterX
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
                    attrs.size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.onHoverStyles [
                    attrs.backgroundColor Colors.Pink;
                    attrs.layout [
                        attrs.size { 
                            Width (fixedSize 75f)
                            Height (fixedSize 75f)
                        }
                    ]
                ]
            ]
            flax [ 
                attrs.backgroundColor sq; 
                attrs.layout [ 
                    attrs.size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.onHover <| dispatch ChangeSquareColor;
            ]
            flax [ 
                attrs.backgroundColor Colors.White; 
                attrs.layout [ 
                    attrs.size { 
                        Width (fixedSize 50f)
                        Height (fixedSize 50f)
                    }
                ];
                attrs.border {
                    Left (1us, Colors.Black)
                    Top (2us, Colors.Black)
                    Right (3us, Colors.Black)
                    Bottom (4us, Colors.Black)
                }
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
                    attrs.size {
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
                    attrs.size { 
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