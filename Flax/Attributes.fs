module Flax.Attributes

open System.Numerics
open ColorModule
open FontMeasurement

let floatMax = System.Single.MaxValue

type FloatingAttributes 
    = Offset of Vector2
    | Expand of Vector2
    | ParentId of string
    | ZIndex of int16
    | AttachPointTarget of AttachPoint
    | AttachPointElement of AttachPoint
    | CaptureMode of PointerCaptureMode
    | AttachTo of AttachTo
and AttachPoint
    = LeftTop
    | LeftCenter
    | LeftBottom
    | CenterTop
    | CenterCenter
    | CenterBottom
    | RightTop
    | RightCenter
    | RightBottom
and PointerCaptureMode
    = Capture
    | Passthrough
and AttachTo
    = Parent
    | ElementWithId
    | Root

type Padding =
    {
        Left: uint16
        Right: uint16
        Top: uint16
        Bottom: uint16
    }

type CornerRadius =
    {
        TopLeft: float32
        TopRight: float32
        BottomRight: float32
        BottomLeft: float32
    }

type [<Struct>] Sizing =
    {
        Width: SizingAxis
        Height: SizingAxis
    }
and SizingAxis
    = Fit of min: float32 * max: float32
    | Grow of min: float32 * max: float32
    | Fixed of float32
    | Percent of float32

type LayoutProps
    = Direction of LayoutDirection
    | Padding of Padding
    | Gap of uint16
    | ChildAlignmentX of LayoutAlignmentX
    | ChildAlignmentY of LayoutAlignmentY
    | Sizing of Sizing
and LayoutDirection
    = LeftToRight
    | TopToBottom
and LayoutAlignmentX
    = Left
    | Right
    | Center
and LayoutAlignmentY
    = Top
    | Bottom
    | Center

let defaultToZero v =
    v
    |> Option.defaultValue 0f

let defaultToMax v =
    v
    |> Option.defaultValue floatMax

let fito min max =
    Fit (defaultToZero min, defaultToMax max)

let fit min max =
    Fit (min, max)

let growo min max =
    Grow (defaultToZero min, defaultToMax max)

let grow min max =
    Grow (min, max)

let fixedSize size =
    Fixed size

let percent size =
    Percent
    <| 
        match size with
        | s when s > 1f -> s / 100f
        | s when s < 0f -> 0f
        | _ -> size

type SizingBuilder () =
    member _.Yield _ : Sizing = 
        { 
            Width = Fit (0f, floatMax)
            Height = Fit (0f, floatMax) 
        }
    member inline _.Run s : LayoutProps = Sizing s

    [<CustomOperation("Width")>]
    member inline _.Width (s: Sizing, sizingAxis) =
        { s with Width = sizingAxis }

    [<CustomOperation("Height")>]
    member inline _.Height (s: Sizing, sizingAxis) =
        { s with Height = sizingAxis }

let size = SizingBuilder ()

type LayoutConfig = 
    {
        Sizing: Sizing
        Direction: LayoutDirection
        Padding: Padding
        Gap: uint16
        ChildAlignment: ChildAlignment
    } 
and ChildAlignment =
    {
        X: LayoutAlignmentX
        Y: LayoutAlignmentY
    }

let defaultSize =
    {
        Width = fit 0f floatMax
        Height = fit 0f floatMax
    }

let emptyLayout =
    {
        Sizing = defaultSize
        Direction = LeftToRight
        Padding = {
            Left = 0us; Right = 0us; Top = 0us; Bottom = 0us;
        }
        Gap = 0us
        ChildAlignment = {
            X = Left;
            Y = Top;
        }
    }

let buildLayoutConfig layout layoutProps =
    layoutProps
    |> List.fold (fun l prop-> 
        match prop with
        | Sizing size ->
            { l with Sizing = size }
        | Direction dr ->
            { l with Direction = dr }
        | Padding pad ->
            { l with Padding = pad }
        | Gap gap -> 
            { l with Gap = gap }
        | ChildAlignmentX cax ->
            { l with ChildAlignment = { l.ChildAlignment with X = cax } }
        | ChildAlignmentY cay ->
            { l with ChildAlignment = { l.ChildAlignment with Y = cay } }
    ) layout 

type BorderProps
    = Left of BorderSide
    | Right of BorderSide
    | Top of BorderSide
    | Bottom of BorderSide
and BorderSide
    = BorderColor of Color
    | BorderWidth of uint16

type PointerState =
    {
        Position: Vector2;
        LeftButtonState: PointerButtonState;
        RightButtonState: PointerButtonState;
    }
and PointerButtonState
    = PressedThisFrame
    | Pressed
    | ReleasedThisFrame
    | Released

type Attributes 
    = Id of string
    | Layout of LayoutProps list
    | BackgroundColor of Color
    | CornerRadius of CornerRadius
    | Image of ImageId * Vector2
    | Floating of FloatingAttributes list
    | Custom
    | Clip of vertical: bool * horizontal: bool
    | Border of BorderProps list
    | OnHoverStyles of Attributes list
    | OnHover of (PointerState -> unit)
and ImageId = string

type TextAttributes
    = Id of string
    | FontId of FontId
    | FontSize of uint16
    | HashStringContents of bool
    | LetterSpacing of uint16
    | LineHeight of uint16
    | TextAlignment of TextAlignment
    | WrapMode of WrapMode
    | TextColor of Color
and TextAlignment
    = Left
    | Right
    | Center
and WrapMode
    = NoWrap
    | Newlines
    | Words

type TextElementConfig =
    {
        Id: string option;
        FontId: string;
        Text: string;
        TextColor: Color;
        Width: float32;
        MinWidth: float32;
        Height: float32;
    }

let emptyTextConfig =
    {
        Id = None;
        FontId = "default"
        Text = ""
        TextColor = Colors.Black
        Width = 0f;
        MinWidth = 0f;
        Height = 0f;
    }

type FloatingConfig =
    {
        Offset: Vector2;
        Expand: Vector2
        ParentId: string
        ZIndex: int16
        AttachPointTarget: AttachPoint
        AttachPointElement: AttachPoint
        AttachTo: AttachTo
        CaptureMode: PointerCaptureMode
    }

let emptyFloatingConfig =
    {
        Offset = Vector2(0f,0f);
        Expand = Vector2(0f,0f);
        ParentId = "";
        ZIndex = 0s;
        AttachPointTarget = LeftTop;
        AttachPointElement = LeftTop;
        AttachTo = Root
        CaptureMode = Passthrough
    }

type ContainerElementConfig =
    {
        Id: string option;
        Layout: LayoutConfig;
        BackgroundColor: Color;
        Borders: ContainerBorders;
        Floating: FloatingConfig option;
        OnHoverStyles: ContainerElementConfig option
        OnHover: (PointerState -> unit) option
    } 
and ContainerBorders = 
    {
        Left: ContainerBorderSide option;
        Right: ContainerBorderSide option;
        Top: ContainerBorderSide option;
        Bottom: ContainerBorderSide option;
    }
and ContainerBorderSide = 
    {
        Color: Color;
        Width: uint16;
    }

let emptyBorders =
    {
        Left = None;
        Right = None;
        Top = None;
        Bottom = None;
    }

let emptyContainerConfig = 
    {
        Id = None;
        Layout = emptyLayout
        BackgroundColor = Colors.Transparent
        Borders = emptyBorders
        Floating = None
        OnHoverStyles = None
        OnHover = None
    }

let handleBorderSide existing side =
    match side with
    | BorderWidth width ->
        existing
        |> Option.map (fun e -> { e with ContainerBorderSide.Width = width })
        |> Option.defaultValue { Width = width; Color = Colors.Transparent }
        |> Some
    | BorderColor color ->
        existing
        |> Option.map (fun e -> { e with Color = color })
        |> Option.defaultValue { Width = 0us; Color = color }
        |> Some

let handleBorderProps (props: BorderProps list) =
    props
    |> List.fold (fun b prop ->
        match prop with
        | BorderProps.Left side ->
            { b with ContainerBorders.Left = handleBorderSide b.Left side }
        | BorderProps.Right side ->
            { b with Right = handleBorderSide b.Right side }
        | BorderProps.Top side ->
            { b with Top = handleBorderSide b.Top side }
        | BorderProps.Bottom side ->
            { b with Bottom = handleBorderSide b.Bottom side }
    ) emptyBorders

let handleFloatingAttributes attributes =
    attributes
    |> List.fold (fun config attribute ->
        match attribute with
        | ParentId parentId ->
            { config with ParentId = parentId }
        | Offset offset ->
            { config with Offset = offset }
        | Expand expand ->
            { config with Expand = expand }
        | ZIndex zindex ->
            { config with ZIndex = zindex }
        | AttachPointTarget target ->
            { config with AttachPointTarget = target }
        | AttachPointElement element ->
            { config with AttachPointElement = element }
        | AttachTo attachTo ->
            { config with AttachTo = attachTo }
        | CaptureMode mode ->
            { config with CaptureMode = mode }
    ) emptyFloatingConfig

let handleAttributes config attribute =
    match attribute with
    | Attributes.Id idString ->
        { config with ContainerElementConfig.Id = Some idString }
    | Layout props ->
        let layout =
            props
            |> buildLayoutConfig config.Layout
        { config with Layout = layout }
    | BackgroundColor color ->
        { config with BackgroundColor = color }
    | Border borderProps ->
        { config with Borders = handleBorderProps borderProps }
    | OnHover handler ->
        { config with OnHover = Some handler }
    | Floating floatingAtts ->
        { config with Floating = Some <| handleFloatingAttributes floatingAtts }
    | _ -> config

let buildContainerConfig attributes =
    let oha, cec = 
        attributes
        |> List.fold (fun (onHoverAtts, ec) attribute-> 
            match attribute with
            | OnHoverStyles atts ->
                onHoverAtts @ atts, ec
            | _ -> onHoverAtts, handleAttributes ec attribute
        ) ([], emptyContainerConfig)
    
    match oha.Length with
    | 0 -> cec
    | _ ->
        let onHoverConfig = 
            oha
            |> List.fold (fun ec attribute ->
                handleAttributes ec attribute
            ) cec
        
        { cec with OnHoverStyles = Some onHoverConfig }

let buildTextConfig attributes =
    attributes
    |> List.fold (fun tec attribute -> 
        match attribute with
        | TextAttributes.Id idString ->
            { tec with TextElementConfig.Id = Some idString }
        | FontId fontId ->
            { tec with FontId = fontId }
        | TextColor color ->
            { tec with TextColor = color }
        | _ -> tec
    ) emptyTextConfig

module attrs = 
    let id str =
        Attributes.Id str
    
    let layout layoutConfigs =
        Layout layoutConfigs
    
    let floating atts =
        Floating atts
    
    let backgroundColor color =
        BackgroundColor color
    
    let border width color =
        Border [
            BorderProps.Left <| BorderSide.BorderColor color
            BorderProps.Left <| BorderSide.BorderWidth width
            BorderProps.Right <| BorderSide.BorderColor color
            BorderProps.Right <| BorderSide.BorderWidth width
            BorderProps.Top <| BorderSide.BorderColor color
            BorderProps.Top <| BorderSide.BorderWidth width
            BorderProps.Bottom <| BorderSide.BorderColor color
            BorderProps.Bottom <| BorderSide.BorderWidth width
        ]
    
    let borders lst =
        lst
        |> List.collect (fun i -> i)
        |> Border
    
    let borderLeft width color =
        [
            BorderProps.Left <| BorderSide.BorderColor color
            BorderProps.Left <| BorderSide.BorderWidth width
        ]

    let borderRight width color =
        [
            BorderProps.Right <| BorderSide.BorderColor color
            BorderProps.Right <| BorderSide.BorderWidth width
        ]

    let borderTop width color =
        [
            BorderProps.Top <| BorderSide.BorderColor color
            BorderProps.Top <| BorderSide.BorderWidth width
        ]

    let borderBottom width color =
        [
            BorderProps.Bottom <| BorderSide.BorderColor color
            BorderProps.Bottom <| BorderSide.BorderWidth width
        ]
    
    let onHoverStyles atts =
        OnHoverStyles atts
    
    let onHover hoverHandler =
        OnHover hoverHandler
    
    let fontId fontId =
        FontId fontId
    
    let fontColor color =
        TextColor color