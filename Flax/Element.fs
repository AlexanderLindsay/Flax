module Flax.Element

open System.Numerics
open Flax.Color

type FloatingConfigProps 
    = Offset of Vector2
    | Expand of Vector2
    | ParentId of string
    | ZIndex of int16
    | AttachPoints of AttachPoint list
    | CaptureMode of PointerCaptureMode
    | AttachTo of AttachTo
and AttachPoint 
    = AttachPointElement of AttachPointLoc
    | AttachPointParent of AttachPointLoc
and AttachPointLoc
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
    = NoAttachment
    | Parent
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

type LayoutProps
    = Direction of LayoutDirection
    | Padding of Padding
    | Gap of uint16
    | ChildAlignment of ChildAlignmentProps list
    | Sizing of LayoutSizingProps list
and LayoutDirection
    = LeftToRight
    | TopToBottom
and ChildAlignmentProps
    = AlignmentX of LayoutAlignmentX
    | AlignmentY of LayoutAlignmentY
and LayoutAlignmentX
    = Left
    | Right
    | Center
and LayoutAlignmentY
    = Top
    | Bottom
    | Center
and SizingAxis
    = Fit of min: float32 * max: float32
    | Grow of min: float32 option * max: float32 option
    | Fixed of float32
    | Percent of float32
and LayoutSizingProps
    = WidthSizing of SizingAxis
    | HeightSizing of SizingAxis

type BorderProps
    = Color of Color
    | Width of BorderWidth
and BorderWidth =
    { 
        Left: uint16
        Right: uint16
        Top: uint16
        Bottom: uint16
        Between: uint16
    }

type Attributes 
    = Id of string
    | Layout of LayoutProps list
    | BackgroundColor of Color
    | CornerRadius of CornerRadius
    | Image of ImageId * Vector2
    | Floating of FloatingConfigProps list
    | Custom
    | Clip of vertical: bool * horizontal: bool
    | Border of BorderProps list
and ImageId = string

type TextAttributes
    = FontId of uint16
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

type ElementId = int

type Element =
    {
        SequenceNumber: int
        Id: ElementId
        Children: Element list
    }

let buildId (id: string) : ElementId =
    id.GetHashCode()

let buildChildId (parentId: int) (index: int) : ElementId =
    System.HashCode.Combine(parentId, index) + 1

let buildElementId (parentId: ElementId) (index: int) (elementId: ElementId) = 
    match elementId with
    | 0 -> buildChildId parentId index
    | e -> e