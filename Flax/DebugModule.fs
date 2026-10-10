module Flax.DebugModule

open Element
open ColorModule

module DebugColors = 
    let backgroundColor = Colors.Custom 68 17 81 255
    let evenRowColor = Colors.Custom 20 20 20 255
    let oddRowColor = Colors.Custom 75 75 75 255
    let borderColor = Colors.Custom 200 200 200 255
    let textColor = Colors.Custom 200 200 200 255
    let subtitleColor = Colors.Custom 150 150 150 255
    let selectedDebugInnerColor = Colors.Custom 200 25 25 255
    let selectedDebugOuterColor = Colors.Custom 200 200 200 255

type ElementDebugState =
    {
        ElementId: ElementId;
        IsExpanded: bool;
    }

type DebugModel =
    {
        ShowDebug: bool;
        SelectedId: ElementId Option;
        ElementStates: ElementStateMap;
    }
and ElementStateMap = Map<ElementId, ElementDebugState>

let initDebugState = 
    {
        ShowDebug = false;
        SelectedId = None
        ElementStates = Map.empty
    }

type DebugMessage
    = SelectElement of ElementId
    | Deselect
    | ToggleExpandElement of ElementId


let toggleElementExpandState elementId (elements: ElementStateMap) =
    elements
    |> Map.change elementId (fun ele ->
        ele
        |> Option.map (fun es -> 
            { es with IsExpanded = not es.IsExpanded }
        )
        |> Option.defaultValue { ElementId = elementId; IsExpanded = false }
        |> Some
    )

let updateDebugModel msg state =
    match msg with
    | SelectElement elementId ->
        { state with SelectedId = Some elementId }
    | Deselect ->
        { state with SelectedId = None }
    | ToggleExpandElement elementId ->
        { state with ElementStates = toggleElementExpandState elementId state.ElementStates }