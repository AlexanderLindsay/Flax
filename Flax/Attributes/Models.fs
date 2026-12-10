module Flax.Attributes.Models

open Flax.Models
open Flax.FontMeasurement
open System.Numerics
open Flax.Helpers
open Flax.ColorModule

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

type BorderData =
    {
        BorderColor: Color
        LeftBorder: uint16
        RightBorder: uint16
        TopBorder: uint16
        BottomBorder: uint16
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

type PointerButton
    = LeftButton
    | RightButton

type PointerClickType
    = Held
    | Clicked
    | JustReleased

type CaptureMode
    = Passthrough
    | Capture

type PointerEventHandlerUncaptured = (BoundingBox -> PointerState -> unit)
type PointerEventHandler = (BoundingBox -> PointerState -> CaptureMode)

type Attributes 
    = Id of string
    | BackgroundColor of Color
    | CornerRadius of CornerRadius
    | Custom of (BoundingBox -> unit)
    | ClipVertical
    | ClipHorizontal
    | Borders of BorderData
    | OnHover of PointerEventHandlerUncaptured
    | OnExit of PointerEventHandlerUncaptured
    | OnClick of PointerButton * PointerClickType * PointerEventHandler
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
    | CaptureMode of CaptureMode
    | AttachTo of AttachTo
    | AspectRatio of float32
    | HoverAttributes of Attributes list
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
and AttachTo
    = Parent
    | ElementWithId
    | Root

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

type ImageAttributes 
    = Id of string
    | ImageTint of Color
    | CornerRadius of CornerRadius
    | ImageSize of float32 * float32

let getButtonState pointerState button =
    match button with
    | LeftButton -> pointerState.LeftButtonState
    | RightButton -> pointerState.RightButtonState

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

let fillSpace =
    Percent 1f

let percent size =
    Percent size

let defaultSize =
    {
        Width = fit 0f floatMax
        Height = fit 0f floatMax
    }