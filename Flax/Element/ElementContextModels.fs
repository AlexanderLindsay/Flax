module Flax.ElementContextModels

open Element
open FontMeasurement
open ElementTreeModule
open Models
open ColorModule
open Attributes.Models
open Attributes.Configs
open System.Numerics

type ElementDebugState =
    {
        DebugElementId: ElementId;
        IsExpanded: bool;
    }

type DebugModel =
    {
        ShowDebug: bool;
        SelectedId: ElementId Option;
        ElementStates: ElementStateMap;
        ShowMessages: bool;
    }
and ElementStateMap = Map<ElementId, ElementDebugState>

type RenderCommand =
    {
        BoundingBox: BoundingBox
        RenderType: RenderCommandType
        Id: ElementId
    }
and RenderCommandType
    = Rectangle of RectangleData
    | Text of TextData
    | Border of RenderBorderData
    | Image of RenderImage
    | CustomDisplay of CustomData
    | ScissorStart
    | ScissorEnd
and RectangleData =
    {
        BackgroundColor: Color option
        CornerRadius: CornerRadius
    }
and CustomData =
    {
        Handler: BoundingBox -> unit
    }
and RenderBorderData =
    {
        Borders: BorderData
        CornerRadius: CornerRadius
    }
and TextData =
    {
        Text: string
        FontId: string
        TextColor: Color
        WrapMode: WrapMode
    }
and RenderImage =
    {
        ImageId: ImageId
        ImageTint: Color option
        CornerRadius: CornerRadius
    }

type ElementScrollOffset = {
    Offset: Vector2;
    ScrollContainerDimensions: ElementDimensions;
    ContentDimensions: ElementDimensions;
    ClipHorizontal: bool;
    ClipVertical: bool;
}

type ElementMessage = ElementId * ConfigMessage

type ElementContextState = {
    SequenceNumber: int;
    Tree: ElementTree;
    OpenElements: Element list;
    FontState: FontState;
    PointerState: PointerState;
    PreviousPointerState: PointerState;
    PreviousLayout: RenderCommand list;
    DebugState: DebugModel;
    Width: int;
    Height: int;
    ScrollOffsets: Map<ElementId, ElementScrollOffset>;
    Messages: ElementMessage list;
    Options: FlaxOptions;
}

type ElementContextMessage
    = OpenElement of ContainerElementConfig
    | CloseElement
    | SetPointerState of PointerState
    | UpdatePointerState of ImmediatePointerState
    | GetPointerState of AsyncReplyChannel<PointerState>
    | GetHoveredElements of AsyncReplyChannel<ElementId list>
    | UpdateMouseScroll of MouseScrollData
    | SetScrollOffset of ElementId * Vector2
    | GetScrollData of ElementId*AsyncReplyChannel<ElementScrollOffset option>
    | AddTextElement of TextElementConfig * string
    | AddImageElement of ImageElementConfig
    | GetElements of (float32*float32)*AsyncReplyChannel<RenderCommand list>
    | InitRoot of bool
    | DebugUpdate of DebugMessage
    | SetDimensions of Width:int*Height:int
and ImmediatePointerState =
    {
        Position: Vector2;
        LeftButtonState: ImmediatePointerButtonState;
        RightButtonState: ImmediatePointerButtonState;
    }
and ImmediatePointerButtonState
    = CurrentlyPressed
    | CurrentlyReleased
and DebugMessage
    = SelectElement of ElementId
    | Deselect
    | ToggleExpandElement of ElementId
    | ShowMessages
    | SelectMessage of ElementId
and MouseScrollData =
    {
        Delta: Vector2;
        DeltaTime: float32;
    }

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