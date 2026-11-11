module Flax.Attributes.Builders

open Models
open Configs
open Flax.Helpers
open Flax.ColorModule

type BorderBuilder () =
    member _.Yield _ : BorderData =
        emptyBorders
    
    member inline _.Run b : Attributes = Borders b

    [<CustomOperation("Color")>]
    member inline _.Color (b: BorderData, color) =
        { b with
            BorderColor = color;
        }

    [<CustomOperation("All")>]
    member inline _.All (b: BorderData, width) =
        { b with
            LeftBorder = width;
            TopBorder = width;
            RightBorder = width;
            BottomBorder = width;
        }

    [<CustomOperation("Left")>]
    member inline _.Left (b: BorderData, width) =
        { b with
            LeftBorder = width;
        }

    [<CustomOperation("Top")>]
    member inline _.Top (b: BorderData, width) =
        { b with
            TopBorder = width;
        }

    [<CustomOperation("Right")>]
    member inline _.Right (b: BorderData, width) =
        { b with
            RightBorder = width;
        }

    [<CustomOperation("Bottom")>]
    member inline _.Bottom (b: BorderData, width) =
        { b with
            BottomBorder = width;
        }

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