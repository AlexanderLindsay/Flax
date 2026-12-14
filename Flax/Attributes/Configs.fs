module Flax.Attributes.Configs

open Models
open Flax.FontMeasurement
open Flax.Models
open Flax.ColorModule
open System.Numerics
open Flax.Helpers

type ConfigMessage
    = ErrorMessage of string
    | WarningMessage of string

type LayoutConfig = 
    {
        Sizing: Sizing
        Direction: LayoutDirection
        Padding: Padding
        Gap: uint16
        ChildAlignment: ChildAlignment
        AspectRatio: float32
    } 
and ChildAlignment =
    {
        X: AlignmentX
        Y: AlignmentY
    }

type TextElementConfig =
    {
        Id: string option;
        FontId: string;
        RawText: string;
        Text: string;
        TextColor: Color;
        Width: float32;
        MinWidth: float32;
        Height: float32;
        WrapMode: WrapMode;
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
        CaptureMode: CaptureMode
    }

type ContainerElementConfig =
    {
        Id: string option;
        Layout: LayoutConfig;
        BackgroundColor: Color option;
        Borders: BorderData;
        CornerRadius: CornerRadius;
        Floating: FloatingConfig option;
        ClipHorizontal: bool;
        ClipVertical: bool;
        Custom: (BoundingBox -> unit) option;
        OnHover: PointerEventHandlerUncaptured option;
        OnExit: PointerEventHandlerUncaptured option;
        OnClick: (PointerButton * PointerClickType * PointerEventHandler) list
        HoverAttributes: Attributes list;
    } 

type ImageElementConfig =
    {
        Id: string option;
        ImageTint: Color option;
        CornerRadius: CornerRadius;
        Width: float32;
        Height: float32;
        ImageId: ImageId;
    } 

let emptyTextConfig =
    {
        Id = None;
        FontId = "default";
        RawText = "";
        Text = "";
        TextColor = Colors.Black;
        Width = 0f;
        MinWidth = 0f;
        Height = 0f;
        WrapMode = Words;
    }

let emptyFloatingConfig =
    {
        Offset = vec 0f 0f;
        Expand = vec 0f 0f;
        ParentId = "";
        ZIndex = 1s;
        AttachPointTarget = LeftTop;
        AttachPointElement = LeftTop;
        AttachTo = Root
        CaptureMode = Passthrough
    }

let emptyPadding =
    {
        Left = 0us; Right = 0us; Top = 0us; Bottom = 0us;
    }

let emptyLayout =
    {
        Sizing = defaultSize
        Direction = LeftToRight
        Padding = emptyPadding
        Gap = 0us
        ChildAlignment = {
            X = Left;
            Y = Top;
        }
        AspectRatio = 0f
    }

let emptyBorders =
    {
        BorderColor = Colors.Transparent;
        LeftBorder = 0us;
        RightBorder = 0us;
        TopBorder = 0us;
        BottomBorder = 0us;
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
        Layout = emptyLayout;
        BackgroundColor = None;
        Borders = emptyBorders;
        CornerRadius = emptyCornerRadius;
        ClipHorizontal = false;
        ClipVertical = false;
        Custom = None;
        Floating = None;
        OnHover = None;
        OnExit = None;
        OnClick = [];
        HoverAttributes = [];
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