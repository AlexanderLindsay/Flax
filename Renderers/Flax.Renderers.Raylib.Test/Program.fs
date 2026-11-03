module Flax.Renderers.Raylib.Test

open Raylib_cs
open Flax.ColorModule
open Flax.Models
open Flax.Renderers.Raylib
open Flax.Helpers
open Flax.Attributes.Models
open Flax.Attributes.Setup
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement

type ModalState
    = Open
    | Closed

type Model =
    {
        SquareColor: string
        ModalState: ModalState
        Hover: string list
    }

type Message
    = ChangeSquareColor
    | Hover of string
    | ExitHover of string
    | OpenModal
    | CloseModal

let onClick dispatch pointerState =
    match pointerState.LeftButtonState with
    | PressedThisFrame ->
        dispatch ()
    | _ ->
        ()

let onHover dispatch pointerState =
    dispatch ()

let buildFlax model (dispatch: Message -> unit -> unit ) =
    let sq =
        match model.SquareColor with
        | "white" -> Colors.White
        | "blue" -> Colors.Blue
        | _ -> Colors.White
    
    flax "background" [
        attrs.backgroundColor Colors.Gray
        attrs.pad {
            All 10us
        }
        attrs.gap 10us
    ] {
        flax "blue" [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.pad {
                All 10us
            }
            attrs.gap 5us
            attrs.size { 
                Width (fixedSize 200f)
                Height (fixedSize 200f)
            }
            attrs.alignY CenterY
            attrs.alignX Right
        ] {
            flaxText [
                txt.fontColor Colors.White
            ] "Here is some text in a fixed sized box! lots of text, lots of text, lots of text"
            flaxText [
                txt.fontColor Colors.White
            ] "more text more text, here is a bunch more text"
            flax "red" [
                attrs.backgroundColor Colors.Red;
                attrs.size { 
                    Width (fixedSize 20f)
                    Height (fixedSize 20f)
                }
            ]
        }
        flax "redColumn" [ 
            attrs.backgroundColor Colors.Red; 
            attrs.direction TopToBottom
            attrs.pad { All 10us }
            attrs.gap 10us
            attrs.alignX CenterX
            (if List.contains "red" model.Hover then 
                attrs.size { 
                    Width (fixedSize 250f) 
                    Height (fixedSize 350f) 
                } 
            else 
                attrs.size { 
                    Width (fixedSize 200f) 
                    Height (fixedSize 350f) 
                }
            )
            attrs.onHover <| onHover (dispatch <| Hover "red")
            attrs.onExit <| onHover (dispatch <| ExitHover "red")
        ] {
            flax "squareOne" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.cornerRadius {
                    TopLeft 15f
                }
                yield! (
                    if List.contains "pink" model.Hover then 
                        [
                            attrs.backgroundColor Colors.Pink;
                            attrs.size { 
                                Width (fixedSize 75f)
                                Height (fixedSize 75f)
                            }
                        ] 
                    else []
                    )
                attrs.onHover <| onHover (dispatch <| Hover "pink")
                attrs.onExit <| onHover (dispatch <| ExitHover "pink")
            ]
            flax "squareTwo" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 75f)
                    Height (fixedSize 75f)
                }
                attrs.cornerRadius {
                    TopLeft 15f
                    TopRight 5f
                    BottomLeft 8f
                    BottomRight 10f
                }
            ]
            flax "squareThree" [ 
                attrs.backgroundColor sq; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.onHover <| onClick (dispatch ChangeSquareColor)
                attrs.border {
                    All (3us, Colors.Black)
                }
                attrs.cornerRadius {
                    All 5f
                }
            ]
            flax "squareFour" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.border {
                    Left (1us, Colors.Black)
                    Top (2us, Colors.Black)
                    Right (3us, Colors.Black)
                    Bottom (4us, Colors.Black)
                }
                match model.ModalState with
                | Closed ->
                    attrs.onHover <| onClick (dispatch OpenModal)
                | Open ->
                    attrs.onHover <| onClick (dispatch CloseModal)
            ]
            flaxText [
                txt.fontColor Colors.White
            ] "some text"
            flaxImage [
                img.imageSize 50f 50f
            ] "bird"
        }

        flax "text column" [
            attrs.direction TopToBottom
        ] {
            flaxA [
                attrs.pad { Bottom 5us }
            ] {
                flaxText [
                    txt.fontColor Colors.White
                ] "Hello World! moremoremoretexttexttext extra text more text more text, more text, hello"
            }

            flaxText [
                txt.fontColor Colors.White
            ] <| sprintf "Modal State: %O" model.ModalState
        }

        match model.ModalState with
        | Closed -> empty
        | Open ->
            flax "modal overlay" [
                attrs.size {
                    Width (percent 1f)
                    Height (percent 1f)
                }
                attrs.backgroundColor <| Colors.Custom 20 20 20 100
                attrs.attachTo Root
                attrs.captureMode Capture
                attrs.onHover <| onClick (dispatch CloseModal)
            ]
            flax "modal body" [
                attrs.backgroundColor Colors.Pink
                attrs.size { 
                    Width (fixedSize 250f)
                    Height (fixedSize 250f)
                }
                attrs.offset <| vec 75f 25f
                attrs.attachTo Root
                attrs.captureMode Capture
                attrs.ZIndex 2s
            ] {
                flaxText [
                    txt.fontColor Colors.White
                ] "Modal Text Test"
            }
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
        { state with ModalState = Closed; Hover = [] }
    | Hover name ->
        { state with Hover = name :: state.Hover }
    | ExitHover name ->
        let hover' =
            state.Hover 
            |> List.where (fun h -> h <> name)
        { state with Hover = hover' }

let runRayLib () =
    let width = 1200
    let height = 600
    Raylib.InitWindow (width, height, "Hello World")

    Raylib.SetWindowState ConfigFlags.ResizableWindow
    |> ignore

    let defaultFont = bundleFont (Raylib.GetFontDefault()) 10f 1f
    let storedFonts = 
        buildFontStore defaultFont
        |> storeFont "default" defaultFont
    
    let defaultImage = Raylib.LoadTexture("./images/purple checkers board.png")
    let birdImage = Raylib.LoadTexture("./images/bird.png")
    let storedImages =
        defaultImage
        |> bundleImage
        |> buildImageStore
        |> storeImage "bird" (bundleImage birdImage)

    let mutable currentPointerState = buildPointerState None

    let measureFont = (fun (fontId: FontId) (s: string) ->
        let font = getFont fontId storedFonts
        let dim = Raylib.MeasureTextEx(font.Font, s, font.Size, font.Spacing)
        fontDim dim.X dim.Y
    )
    let ec = elementContext width height measureFont currentPointerState

    let mutable state = 
        { 
            SquareColor = "white";
            ModalState = Closed;
            Hover = [];
        }
    
    let mutable showDebug = false

    while Raylib.WindowShouldClose () |> fromCBool |> not do
        Raylib.BeginDrawing ()
        Raylib.ClearBackground (Color.White)

        let keyDPressed = 
            Raylib.IsKeyPressed KeyboardKey.D
            |> fromCBool

        match keyDPressed with
        | false -> ()
        | true ->
            showDebug <- not showDebug
    
        let screenWidth = Raylib.GetScreenWidth()
        let screenHeight = Raylib.GetScreenHeight()
        ec.SetDimensions screenWidth screenHeight

        currentPointerState <- buildPointerState (Some currentPointerState)

        ec.SetPointerState currentPointerState

        let mouseWheelDelta = Raylib.GetMouseWheelMoveV();
        let deltaTime = Raylib.GetFrameTime()
        ec.UpdateMouseScroll mouseWheelDelta deltaTime

        buildFlax state (fun message ->
            fun () ->
                state <- handleMessage state message
        )
        |> build ec (0f, 0f) showDebug
        |> List.iter (renderFlax storedFonts storedImages)

        Raylib.EndDrawing ()
    
    storedImages.DefaultValue :: List.ofSeq storedImages.Values.Values
    |> List.iter (fun image ->
        Raylib.UnloadTexture(image.Texture)
    )

    Raylib.CloseWindow ()

[<EntryPoint>]
let main args =
    runRayLib ()
    0
