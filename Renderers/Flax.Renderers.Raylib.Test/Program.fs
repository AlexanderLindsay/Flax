module Flax.Renderers.Raylib.Test

open Raylib_cs
open Flax.Renderers.Raylib
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement
open Flax.Renderers.Test.Base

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

    let mutable state = init ()
    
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
