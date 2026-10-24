module Flax.Attributes.Configs

open Models
open Flax.Models
open Flax.ColorModule
open System.Numerics
open Flax.Helpers

type ConfigMessage
    = Error of string
    | Warning of string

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

type ContainerElementConfig =
    {
        Id: string option;
        Layout: LayoutConfig;
        BackgroundColor: Color;
        Borders: BorderData;
        CornerRadius: CornerRadius;
        Floating: FloatingConfig option;
        ClipHorizontal: bool;
        ClipVertical: bool;
        Custom: (BoundingBox -> unit) option;
        OnHover: (PointerState -> unit) option;
        OnExit: (PointerState -> unit) option;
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
        AspectRatio = 0f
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
        Layout = emptyLayout;
        BackgroundColor = Colors.Transparent;
        Borders = emptyBorders;
        CornerRadius = emptyCornerRadius;
        ClipHorizontal = false;
        ClipVertical = false;
        Custom = None;
        Floating = None;
        OnHover = None;
        OnExit = None;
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

let zeroOrGreater = sprintf "%s must be => 0"
let lessThanEqualMax = sprintf "%s must be <= %d"
let minLessThanMax = sprintf "%s Minimum must be <= Maximum"
let percentLimits = sprintf "%s must be >= 0 and <= 1.0"

let validateColor label (color: Color) =
    seq {
        if color.R < 0 then yield Error <| zeroOrGreater (label + ".Red")
        if color.R > 255 then yield Error <| lessThanEqualMax (label + ".Red") 255
        if color.G < 0 then yield Error <| zeroOrGreater (label + ".Green")
        if color.G > 255 then yield Error <| lessThanEqualMax (label + ".Green") 255
        if color.B < 0 then yield Error <| zeroOrGreater (label + ".Blue")
        if color.B > 255 then yield Error <| lessThanEqualMax (label + ".Blue") 255
        if color.A < 0 then yield Error <| zeroOrGreater (label + ".Alpha")
        if color.A > 255 then yield Error <| lessThanEqualMax (label + ".Alpha") 255
    }

let validateSize axis sizing =
    seq {
        match sizing with
        | Fit (min, max) ->
            if min < 0f then yield Error <| zeroOrGreater (axis + " Fit Minimum")
            if max < 0f then yield Error <| zeroOrGreater (axis + " Fit Maximum")
            if min > max then yield Error <| minLessThanMax (axis + " Fit")
        | Fixed fs ->
            if fs < 0f then yield Error <| zeroOrGreater (axis + " Fixed Size")
        | Grow (min, max) ->
            if min < 0f then yield Error <| zeroOrGreater (axis + " Grow Minimum")
            if max < 0f then yield Error <| zeroOrGreater (axis + " Grow Maximum")
            if min > max then yield Error <| minLessThanMax (axis + " Grow")
        | Percent p ->
            if p < 0f then yield Error <| percentLimits (axis + " Percent")
    }

let validateBorders borders =
    seq {
        if borders.LeftBorder.BorderWidth < 0us then yield Error <| zeroOrGreater "Left Border"
        yield! validateColor "Left Border" borders.LeftBorder.BorderColor
        if borders.RightBorder.BorderWidth < 0us then yield Error <| zeroOrGreater "Right Border"
        yield! validateColor "Right Border" borders.RightBorder.BorderColor
        if borders.TopBorder.BorderWidth < 0us then yield Error <| zeroOrGreater "Top Border"
        yield! validateColor "Top Border" borders.TopBorder.BorderColor
        if borders.BottomBorder.BorderWidth < 0us then yield Error <| zeroOrGreater "Bottom Border"
        yield! validateColor "Bottom Border" borders.BottomBorder.BorderColor
    }

let validateCornerRadius cornerRadius =
    seq {
        if cornerRadius.TopLeft < 0f then yield Error <| zeroOrGreater "Top Left Corner Radius"
        if cornerRadius.TopRight < 0f then yield Error <| zeroOrGreater "Top Right Corner Radius"
        if cornerRadius.BottomLeft < 0f then yield Error <| zeroOrGreater "Bottom Left Corner Radius"
        if cornerRadius.BottomRight < 0f then yield Error <| zeroOrGreater "Bottom Right Corner Radius"
    }

let validateFloating floating =
    floating
    |> Option.map (fun f ->
        seq {
            if f.Expand.X < 0f then yield Error <| zeroOrGreater "Floating Expand X"
            if f.Expand.Y < 0f then yield Error <| zeroOrGreater "Floating Expand Y"
            if f.ZIndex < 0s then yield Warning "ZIndex should probably be >= 0"
            match f.AttachTo with
            | ElementWithId ->
                if System.String.IsNullOrWhiteSpace f.ParentId then yield Error "A floating element attached to an element id needs to have a supplied element id"
            | _ -> ()
        }
    )
    |> Option.defaultValue Seq.empty

let validateContainer config =
    seq {
        if config.Layout.AspectRatio < 0f then yield Error <| zeroOrGreater "Aspect Ratio"
        if config.Layout.Gap < 0us then yield Error <| zeroOrGreater "Gap"
        if config.Layout.Padding.Left < 0us then yield Warning <| zeroOrGreater "Left Padding"
        if config.Layout.Padding.Top < 0us then yield Warning <| zeroOrGreater "Top Padding"
        if config.Layout.Padding.Right < 0us then yield Warning <| zeroOrGreater "Right Padding"
        if config.Layout.Padding.Right < 0us then yield Warning <| zeroOrGreater "Right Padding"
        yield! validateSize "Width" config.Layout.Sizing.Width
        yield! validateSize "Height" config.Layout.Sizing.Height
        yield! validateBorders config.Borders
        yield! validateCornerRadius config.CornerRadius
        yield! validateFloating config.Floating
    }
    |> List.ofSeq

let validateText config =
    seq {
        if System.String.IsNullOrWhiteSpace config.FontId then yield Error "Font Id can not be null"
        yield! validateColor "Text Color" config.TextColor
    }
    |> List.ofSeq

let validateImage config =
    seq {
        if System.String.IsNullOrWhiteSpace config.ImageId then yield Error "Image Id can not be null"
        yield! validateCornerRadius config.CornerRadius
        if config.ImageTint.IsSome then yield! validateColor "Image Tint" config.ImageTint.Value
        if config.Width < 0f then yield Error <| zeroOrGreater "Image Width"
        if config.Height < 0f then yield Error <| zeroOrGreater "Image Height"
    }
    |> List.ofSeq