module Flax.ElementContextModels

open Element
open FontMeasurement
open ElementTreeModule
open RenderCommands
open Flax.Attributes.Models
open Flax.Attributes.Configs
open System.Numerics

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

type ElementScrollOffset = {
    Offset: Vector2;
    ScrollContainerDimensions: ElementDimensions;
    ContentDimensions: ElementDimensions;
    ClipHorizontal: bool;
    ClipVertical: bool;
}

type ElementContextState = {
    SequenceNumber: int;
    Tree: ElementTree;
    OpenElements: Element list;
    FontState: FontState;
    PointerState: PointerState;
    PreviousPointerState: PointerState;
    PreviousLayout: RenderCommand list;
    DebugState: DebugModel;
    Width: float32;
    Height: float32;
    ScrollOffsets: Map<ElementId, ElementScrollOffset>
}

type ElementContextMessage
    = OpenElement of ContainerElementConfig
    | CloseElement
    | SetPointerState of PointerState
    | UpdateScroll of ScrollData
    | AddTextElement of TextElementConfig * string
    | AddImageElement of ImageElementConfig
    | GetElements of (float32*float32)*AsyncReplyChannel<RenderCommand list>
    | InitRoot of bool
    | DebugUpdate of DebugMessage
and DebugMessage
    = SelectElement of ElementId
    | Deselect
    | ToggleExpandElement of ElementId

type AxisMethods =
    {
        AxisName: string
        GetSize: Element -> float32
        GetMinSize: Element -> float32
        GetPadding: LayoutConfig -> float32
        CheckAlongAxis: LayoutConfig -> bool
        GetSizeAxis: LayoutConfig -> SizingAxis
        UpdateElementSize: ElementTree -> ElementId -> float32 -> ElementTree
        IsClipped: Element -> bool
        IsClippedOffAxis: Element -> bool
    }

type GrowShrinkData =
    {
        Index: int;
        InnerContentSize: float32;
        GrowContainerCount: int;
        TotalPaddingAndGaps: float32;
        ResizableElements: ElementId list;
    }