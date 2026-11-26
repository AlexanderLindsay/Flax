namespace Monogame.Linen

open Models
open GameLoop
open Renderer
open Elmish
open Linen.Models
open Linen.Funcs
open Flax.Helpers
open Flax.Attributes.Setup
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.ElementContextModels
open Flax.FontMeasurement
open Microsoft.Xna.Framework.Input

module Program =
    open Funcs

    let init () =
        {
            DebugFlax = false
            Name = "Hello World"
        }, Cmd.none
    
    let update msg model=
        match msg with
        | ToggleDebug ->
            { model with DebugFlax = not model.DebugFlax }, Cmd.none
        | Quit ->
            model, Cmd.none
    
    let view model dispatch =
        let node =
            flaxA [
                attrs.backgroundColor Colors.Red
                attrs.pad { All 5us }
                attrs.cornerRadius { All 5f }
            ] {
                flaxText [
                    txt.fontColor Colors.Black
                ] model.Name
            }
        
        let flaxInfo = 
            {
                FlaxNode = Some node;
                IsDebug = model.DebugFlax;
                Coor = None;
            }
        
        let items = 
            [
            ]
        
        { Flax = flaxInfo; Items = items }
    
    [<EntryPoint>]
    let main _ =
        let width = 1000
        let height = 800
        let title = "Hello World"

        let config = 
            {
                Width = width
                Height = height
            }
        let initialMouseState = Mouse.GetState ()
        let gameLoop = new GameLoop<int> (config, initialMouseState)
        let pointerState = buildMousePosition initialMouseState

        let onExit _ =
            gameLoop.Exit ()
        
        let measureFont fontId text =
            let width, height = gameLoop.MeasureFont (fontId, text)
            fontDim width height

        let program = Program.mkProgram init update view
        let linen = 
            program
            |> Program.withTermination (function | Quit -> true | _ -> false) onExit
            |> weave width height pointerState measureFont render 0

        gameLoop.SetLinen (linen)
        gameLoop.Run()
        0