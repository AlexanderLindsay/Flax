module Flax.Attributes.Validation

open Models
open Configs
open Flax.ColorModule

let zeroOrGreater = sprintf "%s must be >= 0"
let lessThanEqualMax = sprintf "%s must be <= %d"
let minLessThanMax = sprintf "%s Minimum (%f) must be <= Maximum (%f)"
let percentLowerLimit = sprintf "%s must be >= 0"
let percentUpperLimit = sprintf "%s should be <= 1.0"

let validateColor label (color: Color) =
    [
        color.R, "Red";
        color.G, "Green";
        color.B, "Blue";
        color.A, "Alpha";
    ]
    |> List.toSeq
    |> Seq.collect (fun (value, name) ->
        seq {
            if value < 0 then yield ErrorMessage <| zeroOrGreater (label + "." + name)
            if value > 255 then yield ErrorMessage <| lessThanEqualMax (label + "." + name) 255
        }
    )

let validateSizeAxis axis sizing =
    seq {
        match sizing with
        | Fit (min, max) ->
            if min < 0f then yield ErrorMessage <| zeroOrGreater (axis + " Fit Minimum")
            if max < 0f then yield ErrorMessage <| zeroOrGreater (axis + " Fit Maximum")
            if min > max then yield ErrorMessage <| minLessThanMax (axis + " Fit") min max
        | Fixed fs ->
            if fs < 0f then yield ErrorMessage <| zeroOrGreater (axis + " Fixed Size")
        | Grow (min, max) ->
            if min < 0f then yield ErrorMessage <| zeroOrGreater (axis + " Grow Minimum")
            if max < 0f then yield ErrorMessage <| zeroOrGreater (axis + " Grow Maximum")
            if min > max then yield ErrorMessage <| minLessThanMax (axis + " Grow") min max
        | Percent p ->
            if p < 0f then yield ErrorMessage <| percentLowerLimit (axis + " Percent")
            if p > 1f then yield WarningMessage <| percentUpperLimit (axis + " Percent")
    }

let validateSize (size: Sizing) =
    seq {
        yield! validateSizeAxis "Width" size.Width
        yield! validateSizeAxis "Height" size.Height
    }

let validateBorders borders =
    let widthValidations = 
        [
            borders.LeftBorder, "Left";
            borders.RightBorder, "Right";
            borders.TopBorder, "Top";
            borders.BottomBorder, "Bottom";
        ]
        |> List.toSeq
        |> Seq.collect (fun (width, name) ->
            seq {
                if width < 0us then yield ErrorMessage <| zeroOrGreater (name + " Border")
            }
        )
    seq {
        yield! validateColor "Border Color" borders.BorderColor
        yield! widthValidations
    }

let validateCornerRadius cornerRadius =
    [
        cornerRadius.TopLeft, "Top Left";
        cornerRadius.TopRight, "Top Right";
        cornerRadius.BottomLeft, "Bottom Left";
        cornerRadius.BottomRight, "Bottom Right";
    ]
    |> List.toSeq
    |> Seq.collect (fun (corner, name) ->
        seq {
            if corner < 0f then yield ErrorMessage <| zeroOrGreater ( name + " Corner Radius")
        }
    )

let validateFloating floating =
    floating
    |> Option.map (fun f ->
        seq {
            if f.Expand.X < 0f then yield ErrorMessage <| zeroOrGreater "Floating Expand X"
            if f.Expand.Y < 0f then yield ErrorMessage <| zeroOrGreater "Floating Expand Y"
            if f.ZIndex < 0s then yield WarningMessage "ZIndex should probably be >= 0"
            match f.AttachTo with
            | ElementWithId ->
                if System.String.IsNullOrWhiteSpace f.ParentId then yield ErrorMessage "A floating element attached to an element id needs to have a supplied element id"
            | _ -> ()
        }
    )
    |> Option.defaultValue Seq.empty

let validatePadding padding =
    seq {
        if padding.Left < 0us then yield WarningMessage <| zeroOrGreater "Left Padding"
        if padding.Top < 0us then yield WarningMessage <| zeroOrGreater "Top Padding"
        if padding.Right < 0us then yield WarningMessage <| zeroOrGreater "Right Padding"
        if padding.Bottom < 0us then yield WarningMessage <| zeroOrGreater "Bottom Padding"
    }

let validateLayout layout =
    seq {
        if layout.AspectRatio < 0f then yield ErrorMessage <| zeroOrGreater "Aspect Ratio"
        if layout.Gap < 0us then yield ErrorMessage <| zeroOrGreater "Gap"
        yield! validatePadding layout.Padding
        yield! validateSize layout.Sizing
    }

let validateContainer config =
    seq {
        yield! validateLayout config.Layout
        yield! validateBorders config.Borders
        yield! validateCornerRadius config.CornerRadius
        yield! validateFloating config.Floating
    }
    |> List.ofSeq

let validateText config =
    seq {
        if System.String.IsNullOrWhiteSpace config.FontId then yield ErrorMessage "Font Id can not be null"
        yield! validateColor "Text Color" config.TextColor
    }
    |> List.ofSeq

let validateImage config =
    seq {
        if System.String.IsNullOrWhiteSpace config.ImageId then yield ErrorMessage "Image Id can not be null"
        yield! validateCornerRadius config.CornerRadius
        if config.ImageTint.IsSome then yield! validateColor "Image Tint" config.ImageTint.Value
        if config.Width < 0f then yield ErrorMessage <| zeroOrGreater "Image Width"
        if config.Height < 0f then yield ErrorMessage <| zeroOrGreater "Image Height"
    }
    |> List.ofSeq