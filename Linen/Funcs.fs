namespace Linen

open Models
open LinenAgent

open Elmish

open Flax.ElementBuilder
open Flax.ElementContextModels
open Flax.ElementContext
open Flax.Attributes.Models

type LinenState<'c, 'd, 'l> =
    {
        Agent: LinenLoopState<'d, 'l>
        Renderer: 'c -> RenderCommand list -> unit
        ElementContext: ElementContext
    }

module Funcs =

    let private fromImmediateButtonState buttonState = 
        match buttonState with
        | CurrentlyPressed -> PressedThisFrame
        | CurrentlyReleased -> ReleasedThisFrame

    let private renderNode rendererFunc elementContext location debug node =
        node
        |> build elementContext location debug
        |> rendererFunc

    let weave width height (pointerState: ImmediatePointerState) measureFont renderer data (program: Program<_,_,_,LinenView<'d, 'l>>) =
        let currentPointerState =
            {
                Position = pointerState.Position
                LeftButtonState = fromImmediateButtonState pointerState.LeftButtonState
                RightButtonState = fromImmediateButtonState pointerState.RightButtonState
            }

        let linen =
            {
                Agent = new LinenLoopState<'d, 'l> (data)
                Renderer = renderer
                ElementContext = elementContext width height measureFont currentPointerState
            }

        program
        |> Program.withSetState (fun model dispatch ->
            let linenView = (Program.view program) model dispatch

            linen.Agent.SetLinenView linenView
        )
        |> Program.run

        linen
    
    let linenUpdate linen pointerState scrollState inputState =
        linen.ElementContext.UpdatePointerState pointerState
        linen.ElementContext.UpdateMouseScroll scrollState.WheelDelta scrollState.TimeDelta
        // let hoveredElements = linen.ElementContext.GetHoveredElements ()

        linen.Agent.GetListeners ()
        |> List.iter (fun listener ->
            if listener.Listen inputState (*hoveredElements*) then listener.OnRespond inputState (*hoveredElements*)
        )
    
    let linenDraw rendererContext linen =
        let drawingInfo = linen.Agent.GetDrawingInfo ()

        let (before, after) =
            drawingInfo.Viewables
            |> List.fold (fun (b,a) viewable ->
                match viewable with
                | DrawBefore db -> (db::b, a)
                | DrawAfter da -> (b, da :: a)
            ) ([],[])
        
        before
        |> List.iter (fun d ->
            d drawingInfo.CustomData
        )

        let coor = 
            drawingInfo.Flax.Coor
            |> Option.map (fun v -> v.X, v.Y)
            |> Option.defaultValue (0f, 0f)

        drawingInfo.Flax.FlaxNode
        |> Option.iter (fun node ->
            node
            |> renderNode (linen.Renderer rendererContext) linen.ElementContext coor drawingInfo.Flax.IsDebug
        )

        after
        |> List.iter (fun d ->
            d drawingInfo.CustomData
        )