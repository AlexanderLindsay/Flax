module Raylib.Linen

open System.Numerics
open Elmish
open Raylib_cs
open Flax.Renderers.Raylib
open Flax.Attributes.Setup
open Flax.Attributes.Models
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.ElementContextModels
open Flax.FontMeasurement
open Linen.Models
open Linen.Funcs

type Model =
    {
        Name: string
        ShowDebug: bool
    }

type Msg =
    | NoMessage
    | ToggleShowDebug
    | Quit

let setupFontStore () =
    let defaultFont = bundleFont (Raylib.GetFontDefault()) 10f 1f
    let storedFonts = 
        buildFontStore defaultFont
        |> storeFont "default" defaultFont
    
    storedFonts

let setupImageStore () =
    let defaultImage = Raylib.LoadTexture("./images/purple checkers board.png")
    let birdImage = Raylib.LoadTexture("./images/bird.png")
    let storedImages =
        defaultImage
        |> bundleImage
        |> buildImageStore
        |> storeImage "bird" (bundleImage birdImage)
    
    storedImages

let setupMeasureFont fontStore =

    let measureFont fontId (s: string) =
        let font = getFont fontId fontStore
        let dim = Raylib.MeasureTextEx(font.Font, s, font.Size, font.Spacing)
        fontDim dim.X dim.Y
    
    measureFont

let setupRaylib width height (title: string) =
    Raylib.InitWindow (width, height, title)

let init () =
    { 
        Name = "Hello World!";
        ShowDebug = false;
    }, Cmd.none

let update msg (model: Model) =
    match msg with
    | NoMessage -> model, Cmd.none
    | ToggleShowDebug -> { model with ShowDebug = not model.ShowDebug }, Cmd.none
    | Quit -> model, Cmd.none

let onKeyPress key dispatch =
    {
        Listen = (fun () _ ->
            Raylib.IsKeyPressed key
            |> fromCBool
        )
        OnRespond = (fun () _ ->
            dispatch ()
        )
    }
    |> InputListener

let view model (dispatch: Dispatch<Msg>) =
    let node =
        flaxA [
            attrs.backgroundColor Colors.Red
            attrs.pad { All 5us }
        ] {
            flaxText [
                txt.fontColor Colors.Black
            ] model.Name

            flax "floating parent" [
                attrs.backgroundColor Colors.Blue
            ]
                {
                    flaxText [txt.fontColor Colors.White] "Check"
                    flax "floating" [
                        attrs.backgroundColor Colors.Pink
                        attrs.attachTo Parent
                        attrs.attachPointTarget LeftBottom
                        attrs.attachPointElement LeftTop
                        attrs.direction TopToBottom
                        attrs.pad { All 5us }
                        attrs.gap 5us
                    ] {
                        flaxText [txt.fontColor Colors.White] "One"
                    }
                }
        }
    
    let flaxInfo = 
        {
            FlaxNode = Some node;
            IsDebug = model.ShowDebug;
            Coor = None;
        }
    
    let items = 
        [
        onKeyPress KeyboardKey.D (fun () -> dispatch ToggleShowDebug)
        onKeyPress KeyboardKey.Escape (fun () -> dispatch Quit)
        ]
    
    { Flax = flaxInfo; Items = items }

let getImmediatePointerState () =
    let posVec = Raylib.GetMousePosition()
    let position = new Vector2(posVec.X, posVec.Y)

    let isLeftDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Left)
        |> fromCBool
    let isRightDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Right)
        |> fromCBool

    let isDownToState isDown = if isDown then CurrentlyPressed else CurrentlyReleased
    let leftState =
        isDownToState isLeftDown
    let rightState =
        isDownToState isRightDown
    
    {
        Position = position;
        LeftButtonState = leftState;
        RightButtonState = rightState;
    }

let getScrollState () =
    let mouseWheelDelta = Raylib.GetMouseWheelMoveV();
    let deltaTime = Raylib.GetFrameTime()

    {
        WheelDelta = mouseWheelDelta
        TimeDelta = deltaTime
    }

let loop linen=
    let mutable shouldLoop = true

    while shouldLoop do
        let shouldClose =
            Raylib.WindowShouldClose ()
            |> fromCBool
        
        match shouldClose with
        | true ->
            shouldLoop <- false
        | false ->
            let mouse = getImmediatePointerState ()
            let scroll = getScrollState ()
            linenUpdate linen mouse scroll ()

            Raylib.BeginDrawing ()
            Raylib.ClearBackground (Color.White)

            linenDraw None linen

            Raylib.EndDrawing ()

let unloadImages images =
    images.DefaultValue :: List.ofSeq images.Values.Values
    |> List.iter (fun image ->
        Raylib.UnloadTexture(image.Texture)
    )

let exit () =
    Raylib.CloseWindow ()

let renderFlaxCommands fonts images commands =
    commands
    |> List.iter (renderFlax fonts images)

[<EntryPoint>]
let main args =
    let width = 1000
    let height = 800
    let title = "Hello World"

    setupRaylib width height title

    let fonts = setupFontStore ()
    let images = setupImageStore ()
    let measureFont = setupMeasureFont fonts

    let pointerState = getImmediatePointerState ()

    let onExit _ =
        unloadImages images
        exit ()
    
    let renderer _ cmds =
        renderFlaxCommands fonts images cmds

    let program = Program.mkProgram init update view
    let linen = 
        program
        |> Program.withTermination (function | Quit -> true | _ -> false) onExit
        |> weave width height pointerState measureFont renderer 0

    loop linen
    0
