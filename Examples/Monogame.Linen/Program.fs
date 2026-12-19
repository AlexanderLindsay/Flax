namespace Monogame.Linen

open Models
open GameLoop
open Elmish
open Linen.Models
open Linen.Funcs
open Flax.Attributes.Setup
open Flax.Attributes.Models
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.FontMeasurement
open Flax.Renderers.Monogame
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
    
    let onKeyRelease key dispatch =
        {
            Listen = (fun inputs _ ->
                inputs.LastKeyboardState.IsKeyDown key &&
                inputs.KeyboardState.IsKeyUp key
            )
            OnRespond = (fun _ _ ->
                dispatch ()
            )
        }
        |> InputListener
    
    let view model dispatch =
        let node =
            flaxA [
                attrs.pad { All 50us }
            ] {
                flaxA [
                    attrs.backgroundColor Colors.Red
                    attrs.pad { All 5us }
                    attrs.cornerRadius { All 5f }
                    attrs.border { All 2us }
                    attrs.gap 15us
                ] {
                    flaxText [
                        txt.fontColor Colors.Black
                    ] model.Name

                    flaxA [
                        attrs.direction TopToBottom
                        attrs.gap 15us
                    ] {
                        flaxA [
                            attrs.backgroundColor Colors.Pink
                            attrs.size { Width (fixedSize 50f); Height (fixedSize 50f)}
                        ] {}
                        flaxImage [
                            img.imageSize 50f 50f
                        ] "bird"
                    }
                }
            }
        
        let flaxInfo = 
            {
                FlaxNode = Some node;
                IsDebug = model.DebugFlax;
                Coor = None;
            }
        
        let items = 
            [
                onKeyRelease Keys.D (fun () -> dispatch ToggleDebug)
            ]
        
        { Flax = flaxInfo; Items = items }
    
    [<EntryPoint>]
    let main _ =
        let width = 1000
        let height = 800
        let title = "Hello World"

        let config = 
            {
                Title = title
                Width = width
                Height = height
            }
        let initialInputs = buildInputs None
        let gameLoop = new GameLoop<int> (config, initialInputs)
        let pointerState = buildMousePosition initialInputs.MouseState

        let onExit _ =
            gameLoop.Exit ()
        
        let measureFont fontId text =
            let x, y = gameLoop.MeasureFont (fontId, text)
            fontDim x y

        let program = Program.mkProgram init update view
        let linen = 
            program
            |> Program.withTermination (function | Quit -> true | _ -> false) onExit
            |> weave width height pointerState measureFont Renderer.render 0

        gameLoop.SetLinen (linen)
        gameLoop.Run()
        0