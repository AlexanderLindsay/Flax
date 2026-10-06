module Flax.DebugModule

open Models
open Element
open ColorModule

let DebugColors = [|
    Colors.Custom 68 17 81 255;
    Colors.Custom 136 54 119 255;
    Colors.Custom 202 97 195 255;
    Colors.Custom 238 133 181 255;
    Colors.Custom 255 149 140 255;
|]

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
    | ExpandElement of ElementId
    | CollapseElement of ElementId


let setElementExpandState isExpanded elementId (elements: ElementStateMap) =
    elements
    |> Map.change elementId (fun ele ->
        ele
        |> Option.map (fun es -> 
            { es with IsExpanded = isExpanded }
        )
        |> Option.defaultValue { ElementId = elementId; IsExpanded = isExpanded }
        |> Some
    )

let updateDebugModel msg state =
    match msg with
    | SelectElement elementId ->
        { state with SelectedId = Some elementId }
    | Deselect ->
        { state with SelectedId = None }
    | ExpandElement elementId ->
        { state with ElementStates = setElementExpandState true elementId state.ElementStates }
    | CollapseElement elementId ->
        { state with ElementStates = setElementExpandState false elementId state.ElementStates }