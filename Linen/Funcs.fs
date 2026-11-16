namespace Linen

open Models
open LinenAgent

open Elmish

open Flax.ElementBuilder
open Flax.ElementContextModels
open Flax.ElementContext
open Flax.Attributes.Models

type LinenState =
    {
        Agent: LinenLoopState
        Renderer: RenderCommand list -> unit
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

    let weave width height (pointerState: ImmediatePointerState) measureFont renderer program =
        let currentPointerState =
            {
                Position = pointerState.Position
                LeftButtonState = fromImmediateButtonState pointerState.LeftButtonState
                RightButtonState = fromImmediateButtonState pointerState.RightButtonState
            }

        let linen =
            {
                Agent = new LinenLoopState ()
                Renderer = renderer
                ElementContext = elementContext width height measureFont currentPointerState
            }

        program
        |> Program.withSetState (fun model dispatch ->
            let viewResults = (Program.view program) model dispatch

            let viewables, listeners =
                viewResults
                |> List.fold (fun (v,l) vr ->
                    match vr with
                    | Viewable vi -> (vi::v, l)
                    | InputListener il -> (v, il :: l)
                ) ([],[])

            linen.Agent.SetViewables viewables
            linen.Agent.SetListeners listeners
        )
        |> Program.run

        linen
    
    let linenUpdate linen pointerState scrollState =
        linen.ElementContext.UpdatePointerState pointerState
        linen.ElementContext.UpdateMouseScroll scrollState.WheelDelta scrollState.TimeDelta

        linen.Agent.GetListeners ()
        |> List.iter (fun listener ->
            if listener.Listen () then listener.OnRespond ()
        )
    
    let linenDraw linen =
        let viewables = linen.Agent.GetViewables ()
        viewables
        |> List.iter (fun v -> 
            match v with
            | CustomView f -> f ()
            | Element e ->
                e
                |> renderNode linen.Renderer linen.ElementContext (0f, 0f) false
            | DebugElement e ->
                e
                |> renderNode linen.Renderer linen.ElementContext (0f, 0f) true
        )