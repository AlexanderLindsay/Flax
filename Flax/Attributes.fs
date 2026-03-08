module Flax.Attributes

open System.Numerics
open ColorModule
open FontMeasurement

let floatMax = System.Single.MaxValue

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

let vec x y =
    new Vector2 (x,y)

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

let defaultSize =
    {
        Width = fit 0f floatMax
        Height = fit 0f floatMax
    }

type BorderData =
    {
        LeftBorder: BorderSide
        RightBorder: BorderSide
        TopBorder: BorderSide
        BottomBorder: BorderSide
    }
and BorderSide =
    {
        BorderColor: Color
        BorderWidth: uint16
    }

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
    | BackgroundColor of Color
    | CornerRadius of CornerRadius
    | Image of ImageId
    | Custom
    | Clip of vertical: bool * horizontal: bool
    | Borders of BorderData
    | OnHover of (PointerState -> unit)
    | OnExit of (PointerState -> unit)
    | Direction of LayoutDirection
    | Padding of Padding
    | Gap of uint16
    | ChildAlignmentX of AlignmentX
    | ChildAlignmentY of AlignmentY
    | Sizing of Sizing
    | Offset of Vector2
    | Expand of Vector2
    | ParentId of string
    | ZIndex of int16
    | AttachPointTarget of AttachPoint
    | AttachPointElement of AttachPoint
    | CaptureMode of PointerCaptureMode
    | AttachTo of AttachTo
and LayoutDirection
    = LeftToRight
    | TopToBottom
and AlignmentX
    = Left
    | Right
    | CenterX
and AlignmentY
    = Top
    | Bottom
    | CenterY
and ImageId = string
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
        X: AlignmentX
        Y: AlignmentY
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

type TextAttributes
    = Id of string
    | FontId of FontId
    | FontSize of uint16
    | HashStringContents of bool
    | LetterSpacing of uint16
    | LineHeight of uint16
    | TextAlignment of AlignmentX
    | WrapMode of WrapMode
    | TextColor of Color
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
        ZIndex = 1s;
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
        Borders: BorderData;
        CornerRadius: CornerRadius;
        Floating: FloatingConfig option;
        OnHover: (PointerState -> unit) option
        OnExit: (PointerState -> unit) option
    } 

let emptyBorderSide =
    {
        BorderWidth = 0us;
        BorderColor = Colors.Transparent;
    }

let emptyBorders =
    {
        LeftBorder = emptyBorderSide;
        RightBorder = emptyBorderSide;
        TopBorder = emptyBorderSide;
        BottomBorder = emptyBorderSide;
    }

let emptyCornerRadius =
    {
        TopLeft = 0f;
        TopRight = 0f;
        BottomRight = 0f;
        BottomLeft = 0f;
    }

let emptyContainerConfig = 
    {
        Id = None;
        Layout = emptyLayout
        BackgroundColor = Colors.Transparent
        Borders = emptyBorders
        CornerRadius = emptyCornerRadius
        Floating = None
        OnHover = None
        OnExit = None
    }

type ImageAttributes 
    = Id of string
    | ImageTint of Color
    | CornerRadius of CornerRadius
    | ImageSize of float32 * float32

type ImageElementConfig =
    {
        Id: string option;
        ImageTint: Color option;
        CornerRadius: CornerRadius;
        Width: float32;
        Height: float32;
        ImageId: ImageId;
    } 

let emptyImageConfig =
    {
        Id = None;
        ImageTint = None;
        CornerRadius = emptyCornerRadius;
        Width = 0f;
        Height = 0f;
        ImageId = "";
    }

let updateLayout update config =
    { config with Layout = update config.Layout }

let updateFloating update config =
    let floating' =
        config.Floating
        |> Option.map update
        |> Option.defaultWith (fun () ->
            emptyFloatingConfig
            |> update
        )
        |> Some
    { config with Floating = floating' }

let handleAttributes config attribute =
    match attribute with
    | Attributes.Id idString ->
        { config with ContainerElementConfig.Id = Some idString }
    | Attributes.Sizing size ->
        config
        |> updateLayout (fun l -> { l with Sizing = size })
    | Direction dr ->
        config
        |> updateLayout (fun l -> { l with Direction = dr })
    | Padding pad ->
        config
        |> updateLayout (fun l -> { l with Padding = pad })
    | Gap gap -> 
        config
        |> updateLayout (fun l -> { l with Gap = gap })
    | ChildAlignmentX cax ->
        config
        |> updateLayout (fun l -> { l with ChildAlignment = { l.ChildAlignment with X = cax } })
    | ChildAlignmentY cay ->
        config
        |> updateLayout (fun l -> { l with ChildAlignment = { l.ChildAlignment with Y = cay } })
    | BackgroundColor color ->
        { config with BackgroundColor = color }
    | Borders borderData ->
        { config with Borders = borderData }
    | Attributes.CornerRadius cr ->
        { config with CornerRadius = cr }
    | OnHover handler ->
        { config with OnHover = Some handler }
    | OnExit handler ->
        { config with OnExit = Some handler }
    | ParentId parentId ->
        config
        |> updateFloating (fun f -> { f with ParentId = parentId })
    | Offset offset ->
        config
        |> updateFloating (fun f -> { f with Offset = offset })
    | Expand expand ->
        config
        |> updateFloating (fun f -> { f with Expand = expand })
    | ZIndex zindex ->
        config
        |> updateFloating (fun f -> { f with ZIndex = zindex })
    | AttachPointTarget target ->
        config
        |> updateFloating (fun f -> { f with AttachPointTarget = target })
    | AttachPointElement element ->
        config
        |> updateFloating (fun f -> { f with AttachPointElement = element })
    | AttachTo attachTo ->
        config
        |> updateFloating (fun f -> { f with AttachTo = attachTo })
    | CaptureMode mode ->
        config
        |> updateFloating (fun f -> { f with CaptureMode = mode })
    | _ -> config

let buildContainerConfig attributes =
    attributes
    |> List.fold handleAttributes emptyContainerConfig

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

let buildImageConfig image attributes =
    let config = { emptyImageConfig with ImageId = image }

    attributes
    |> List.fold (fun img attribute ->
        match attribute with
        | Id idString ->
            { img with ImageElementConfig.Id = Some idString }
        | ImageTint color ->
            { img with ImageTint = Some color }
        | CornerRadius cornerRadius ->
            { img with CornerRadius = cornerRadius }
        | ImageSize (width, height) ->
            { img with Width = width; Height = height }
    ) config

module attrs = 
    let id str =
        Attributes.Id str
    
    let alignX (alignment: AlignmentX) =
        ChildAlignmentX alignment

    let alignY (alignment: AlignmentY) =
        ChildAlignmentY alignment
    
    let gap gap =
        Gap gap
    
    let direction direction =
        Direction direction
    
    let offset offset =
        Offset offset

    let expand expand =
        Expand expand
    
    let attachTargetId targetId =
        ParentId targetId

    let ZIndex zindex =
        ZIndex zindex
    
    let attachPointTarget attachPoint =
        AttachPointTarget attachPoint

    let attachPointElement attachPoint =
        AttachPointElement attachPoint
    
    let captureMode mode =
        CaptureMode mode
    
    let attachTo attach =
        AttachTo attach
    
    let backgroundColor color =
        BackgroundColor color
    
    let onHover hoverHandler =
        OnHover hoverHandler

    let onExit exitHandler =
        OnExit exitHandler
    
    let fontId fontId =
        FontId fontId
    
    let fontColor color =
        TextColor color
    
    let imageSize width height =
        ImageSize (width, height)
    
    type BorderBuilder () =
        member _.Yield _ : BorderData =
            {
                LeftBorder = emptyBorderSide;
                TopBorder = emptyBorderSide;
                RightBorder = emptyBorderSide;
                BottomBorder = emptyBorderSide;
            }
        
        member inline _.Run b : Attributes = Borders b

        [<CustomOperation("All")>]
        member inline _.All (b: BorderData, widthColor) =
            let (width, color) = widthColor
            let side = { BorderColor = color; BorderWidth = width }
            {
                LeftBorder = side;
                TopBorder = side;
                RightBorder = side;
                BottomBorder = side;
            }

        [<CustomOperation("Left")>]
        member inline _.Left (b: BorderData, widthColor) =
            let (width, color) = widthColor
            let side = { BorderColor = color; BorderWidth = width }
            { b with
                LeftBorder = side;
            }

        [<CustomOperation("Top")>]
        member inline _.Top (b: BorderData, widthColor) =
            let (width, color) = widthColor
            let side = { BorderColor = color; BorderWidth = width }
            { b with
                TopBorder = side;
            }

        [<CustomOperation("Right")>]
        member inline _.Right (b: BorderData, widthColor) =
            let (width, color) = widthColor
            let side = { BorderColor = color; BorderWidth = width }
            { b with
                RightBorder = side;
            }

        [<CustomOperation("Bottom")>]
        member inline _.Bottom (b: BorderData, widthColor) =
            let (width, color) = widthColor
            let side = { BorderColor = color; BorderWidth = width }
            { b with
                BottomBorder = side;
            }
    
    let border = BorderBuilder ()

    type CornerRadiusBuilder<'T> (toAttr: CornerRadius -> 'T) =
        member _.Yield _ : CornerRadius =
            {
                TopLeft = 0f;
                TopRight = 0f;
                BottomRight = 0f;
                BottomLeft = 0f;
            }
        
        member _.Run cr : 'T = toAttr cr

        [<CustomOperation("All")>]
        member inline _.All (_: CornerRadius, radius) =
            {
                TopLeft = radius;
                TopRight = radius;
                BottomRight = radius;
                BottomLeft = radius;
            }

        [<CustomOperation("TopLeft")>]
        member inline _.TopLeft (cr: CornerRadius, radius) =
            { cr with
                TopLeft = radius;
            }

        [<CustomOperation("TopRight")>]
        member inline _.TopRight (cr: CornerRadius, radius) =
            { cr with
                TopRight = radius;
            }

        [<CustomOperation("BottomRight")>]
        member inline _.BottomRight (cr: CornerRadius, radius) =
            { cr with
                BottomRight = radius;
            }

        [<CustomOperation("BottomLeft")>]
        member inline _.BottomLeft (cr: CornerRadius, radius) =
            { cr with
                BottomLeft = radius;
            }
    
    let cornerRadius = CornerRadiusBuilder (fun cr -> Attributes.CornerRadius cr)
    let cornerRadius_img = CornerRadiusBuilder (fun cr -> ImageAttributes.CornerRadius cr)
    
    type SizingBuilder () =
        member _.Yield _ : Sizing = 
            { 
                Width = Fit (0f, floatMax)
                Height = Fit (0f, floatMax) 
            }
        member inline _.Run s : Attributes = Sizing s

        [<CustomOperation("Width")>]
        member inline _.Width (s: Sizing, sizingAxis) =
            { s with Width = sizingAxis }

        [<CustomOperation("Height")>]
        member inline _.Height (s: Sizing, sizingAxis) =
            { s with Height = sizingAxis }

    let size = SizingBuilder ()

    type PaddingBuilder () =
        member _.Yield _ : Padding =
            {
                Left = 0us;
                Top = 0us;
                Right = 0us;
                Bottom = 0us;
            }
        
        member inline _.Run p : Attributes = Padding p

        [<CustomOperation("All")>]
        member inline _.All (p: Padding, value) =
            {
                Padding.Left = value;
                Top = value;
                Right = value;
                Bottom = value;
            }
        
        [<CustomOperation("X")>]
        member inline _.X (p: Padding, value) =
            { p with
                Left = value;
                Right = value;
            }

        [<CustomOperation("Y")>]
        member inline _.Y (p: Padding, value) =
            { p with
                Top = value;
                Bottom = value;
            }

        [<CustomOperation("Left")>]
        member inline _.Left (p: Padding, value) =
            { p with
                Left = value;
            }

        [<CustomOperation("Top")>]
        member inline _.Top (p: Padding, value) =
            { p with
                Top = value;
            }

        [<CustomOperation("Right")>]
        member inline _.Right (p: Padding, value) =
            { p with
                Right = value;
            }

        [<CustomOperation("Bottom")>]
        member inline _.Bottom (p: Padding, value) =
            { p with
                Bottom = value;
            }

    let pad = PaddingBuilder ()