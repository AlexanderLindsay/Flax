module Tests.Flax.Attributes.Validation

open Expecto
open Flax.Attributes.Configs
open Flax.Attributes.Validation
open Flax.Attributes.Models
open Tests.Generators
open Flax.Helpers

[<Tests>]
let flaxAttributeValidationTests =
    testList "Attribute Validation" [
        testList "Color" [
            testCase "red less than zero | -200" <| fun _ ->
                let label = "test"
                let r = -200
                let msg = sprintf "%s must be >= 0" (label + ".Red")
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "red less than zero | -1" <| fun _ ->
                let label = "test"
                let r = -1
                let msg = sprintf "%s must be >= 0" (label + ".Red")
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "green less than zero | -1" <| fun _ ->
                let label = "test"
                let g = -1
                let msg = sprintf "%s must be >= 0" (label + ".Green")
                let color = Flax.ColorModule.color 0 g 0 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "blue less than zero | -1" <| fun _ ->
                let label = "test"
                let b = -1
                let msg = sprintf "%s must be >= 0" (label + ".Blue")
                let color = Flax.ColorModule.color 0 0 b 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "alpha less than zero | -1" <| fun _ ->
                let label = "test"
                let a = -1
                let msg = sprintf "%s must be >= 0" (label + ".Alpha")
                let color = Flax.ColorModule.color 0 0 0 a

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "red greater than 255 | 400" <| fun _ ->
                let label = "test"
                let r = 400
                let msg = sprintf "%s must be <= %d" (label + ".Red") 255
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "red greater than 255 | 256" <| fun _ ->
                let label = "test"
                let r = 256
                let msg = sprintf "%s must be <= %d" (label + ".Red") 255
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color
                let expected = seq { ErrorMessage msg }

                Expect.sequenceContainsOrder actual expected "should create error message"
            testCase "red valid 0" <| fun _ ->
                let label = "test"
                let r = 0
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
            testCase "red valid 50" <| fun _ ->
                let label = "test"
                let r = 50
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
            testCase "red valid 255" <| fun _ ->
                let label = "test"
                let r = 255
                let color = Flax.ColorModule.color r 0 0 0

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
            testCase "green valid 255" <| fun _ ->
                let label = "test"
                let g = 255
                let color = Flax.ColorModule.color 0 g 0 0

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
            testCase "blue valid 255" <| fun _ ->
                let label = "test"
                let b = 255
                let color = Flax.ColorModule.color 0 0 b 0

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
            testCase "alpha valid 255" <| fun _ ->
                let label = "test"
                let a = 255
                let color = Flax.ColorModule.color 0 0 0 a

                let actual = validateColor label color

                Expect.isEmpty actual "no error messages"
        ]
        testList "Sizing" [
            testProperty "Fit" <| fun minNF maxNF ->
                let min = normalFloatTo32 minNF
                let max = normalFloatTo32 maxNF
                let size = Fit (min,max)

                let axis = "test"

                let actual = validateSizeAxis axis size

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let minLessThanMaxMsg = sprintf "%s Minimum (%f) must be <= Maximum (%f)"

                let expected = seq {
                    if min < 0f then yield ErrorMessage <| lessThanZeroMsg (axis + " Fit Minimum")
                    if max < 0f then yield ErrorMessage <| lessThanZeroMsg (axis + " Fit Maximum")
                    if min > max then yield ErrorMessage <| minLessThanMaxMsg (axis + " Fit") min max
                }

                Expect.sequenceContainsOrder actual expected "fit messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "Grow" <| fun minNF maxNF ->
                let min = normalFloatTo32 minNF
                let max = normalFloatTo32 maxNF
                let size = Grow (min,max)

                let axis = "test"

                let actual = validateSizeAxis axis size

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let minLessThanMaxMsg = sprintf "%s Minimum (%f) must be <= Maximum (%f)"

                let expected = seq {
                    if min < 0f then yield ErrorMessage <| lessThanZeroMsg (axis + " Grow Minimum")
                    if max < 0f then yield ErrorMessage <| lessThanZeroMsg (axis + " Grow Maximum")
                    if min > max then yield ErrorMessage <| minLessThanMaxMsg (axis + " Grow") min max
                }

                Expect.sequenceContainsOrder actual expected "grow messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "Fixed" <| fun sizeNF ->
                let fixedSize = normalFloatTo32 sizeNF
                let size = Fixed fixedSize

                let axis = "test"
                let actual = validateSizeAxis axis size

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = seq {
                    if fixedSize < 0f then yield ErrorMessage <| lessThanZeroMsg (axis + " Fixed Size")
                }

                Expect.sequenceContainsOrder actual expected "fixed messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "Percent" <| fun percentNF ->
                let percent = normalFloatTo32 percentNF
                let size = Percent percent

                let axis = "test"
                let actual = validateSizeAxis axis size

                let percentLowerMsg = sprintf "%s must be >= 0"
                let percentUpperMsg = sprintf "%s should be <= 1.0"

                let expected = seq {
                    if percent < 0f then yield ErrorMessage <| percentLowerMsg (axis + " Percent")
                    if percent > 1f then yield WarningMessage <| percentUpperMsg (axis + " Percent")
                }

                Expect.sequenceContainsOrder actual expected "percent messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testPropertyWithConfig sizingConfig "Sizing" <| fun width height ->
                let sizing = { Width = width; Height = height }

                let actual = validateSize sizing

                let expected =
                    seq {
                        yield! validateSizeAxis "Width" sizing.Width
                        yield! validateSizeAxis "Height" sizing.Height
                    }
                
                Expect.sequenceContainsOrder actual expected "Sizing"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Borders" [
            testProperty "width" <| fun l t r b ->
                let borderColor = Flax.ColorModule.Colors.Transparent

                let borders =
                    {
                        LeftBorder = { BorderWidth = l; BorderColor = borderColor }
                        TopBorder = { BorderWidth = t; BorderColor = borderColor }
                        RightBorder = { BorderWidth = r; BorderColor = borderColor }
                        BottomBorder = { BorderWidth = b; BorderColor = borderColor }
                    }
                
                let actual = validateBorders borders

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected =
                    seq {
                        if l < 0us then yield ErrorMessage <| lessThanZeroMsg "Left Border"
                        if t < 0us then yield ErrorMessage <| lessThanZeroMsg "Top Border"
                        if r < 0us then yield ErrorMessage <| lessThanZeroMsg "Right Border"
                        if b < 0us then yield ErrorMessage <| lessThanZeroMsg "Bottom Border"
                    }
                

                Expect.sequenceContainsOrder actual expected "border width messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testPropertyWithConfig invalidColorGenConfig "colors" <| fun l t r b ->
                let width = 0us
                let borders =
                    {
                        LeftBorder = { BorderWidth = width; BorderColor = l }
                        TopBorder = { BorderWidth = width; BorderColor = t }
                        RightBorder = { BorderWidth = width; BorderColor = r }
                        BottomBorder = { BorderWidth = width; BorderColor = b }
                    }
                
                let actual = validateBorders borders
                let expected =
                    seq {
                        yield! validateColor "Left Border" borders.LeftBorder.BorderColor
                        yield! validateColor "Right Border" borders.RightBorder.BorderColor
                        yield! validateColor "Top Border" borders.TopBorder.BorderColor
                        yield! validateColor "Bottom Border" borders.BottomBorder.BorderColor
                    }

                Expect.sequenceContainsOrder actual expected "border color messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Corner Radius" [
            testProperty "Top Left" <| fun radiusNF ->
                let radius = normalFloatTo32 radiusNF

                let corners = 
                    {
                        TopLeft = radius;
                        TopRight = 0f;
                        BottomLeft = 0f;
                        BottomRight = 0f;
                    }
                
                let actual = validateCornerRadius corners

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = seq {
                    if radius < 0f then yield ErrorMessage <| lessThanZeroMsg "Top Left Corner Radius"
                }

                Expect.sequenceContainsOrder actual expected "top left"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"

            testProperty "Check all corners" <| fun tlNF trNF blNF brNF ->
                let tl = normalFloatTo32 tlNF
                let tr = normalFloatTo32 trNF
                let bl = normalFloatTo32 blNF
                let br = normalFloatTo32 brNF

                let corners = 
                    {
                        TopLeft = tl;
                        TopRight = tr;
                        BottomLeft = bl;
                        BottomRight = br;
                    }
                
                let actual = validateCornerRadius corners

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = seq {
                    if tl < 0f then yield ErrorMessage <| lessThanZeroMsg "Top Left Corner Radius"
                    if tr < 0f then yield ErrorMessage <| lessThanZeroMsg "Top Right Corner Radius"
                    if bl < 0f then yield ErrorMessage <| lessThanZeroMsg "Bottom Left Corner Radius"
                    if br < 0f then yield ErrorMessage <| lessThanZeroMsg "Bottom Right Corner Radius"
                }

                Expect.sequenceContainsOrder actual expected "messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Floating Config" [
            testCase "no config" <| fun _ ->
                let actual = validateFloating None
                Expect.isEmpty actual "no messages"
            testCase "attach to" <| fun _ ->
                let config =
                    {
                        Expand = vec 0f 0f
                        ZIndex = 0s
                        Offset = vec 0f 0f
                        ParentId = ""
                        AttachPointTarget = LeftTop
                        AttachPointElement = LeftTop
                        AttachTo = ElementWithId
                        CaptureMode = Capture
                    }
                
                let actual = validateFloating <| Some config

                let expected = seq {
                    yield ErrorMessage "A floating element attached to an element id needs to have a supplied element id"
                }

                Expect.sequenceContainsOrder actual expected "messages"
            testProperty "ZIndex" <| fun zindex ->
                let config =
                    {
                        Expand = vec 0f 0f
                        ZIndex = zindex
                        Offset = vec 0f 0f
                        ParentId = ""
                        AttachPointTarget = LeftTop
                        AttachPointElement = LeftTop
                        AttachTo = Root
                        CaptureMode = Capture
                    }
                
                let actual = validateFloating <| Some config

                let expected = seq {
                    if zindex < 0s then yield WarningMessage "ZIndex should probably be >= 0"
                }

                Expect.sequenceContainsOrder actual expected "messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "Expand" <| fun xNF yNF ->
                let x = normalFloatTo32 xNF
                let y = normalFloatTo32 yNF

                let config =
                    {
                        Expand = vec x y
                        ZIndex = 0s
                        Offset = vec 0f 0f
                        ParentId = ""
                        AttachPointTarget = LeftTop
                        AttachPointElement = LeftTop
                        AttachTo = Root
                        CaptureMode = Capture
                    }
                
                let actual = validateFloating <| Some config

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = seq {
                    if x < 0f then yield ErrorMessage <| lessThanZeroMsg "Floating Expand X"
                    if y < 0f then yield ErrorMessage <| lessThanZeroMsg "Floating Expand Y"
                }

                Expect.sequenceContainsOrder actual expected "messages"

                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Text Config" [
            testCase "valid font" <| fun _ ->
                let textColor = Flax.ColorModule.Colors.Transparent
                let textConfig =
                    {
                        Id = None
                        FontId = "test"
                        TextColor = textColor
                        RawText = ""
                        Text = ""
                        Width = 0f
                        MinWidth = 0f
                        Height = 0F
                    }
                
                let actual = validateText textConfig

                Expect.isEmpty actual "valid text config"
            testCase "missing font" <| fun _ ->
                let textColor = Flax.ColorModule.Colors.Transparent
                let textConfig =
                    {
                        Id = None
                        FontId = ""
                        TextColor = textColor
                        RawText = ""
                        Text = ""
                        Width = 0f
                        MinWidth = 0f
                        Height = 0F
                    }
                
                let actual = validateText textConfig
                let expected = [
                    ErrorMessage "Font Id can not be null"
                ]

                Expect.equal actual expected "font id"
            testPropertyWithConfig invalidColorGenConfig "invalid color" <| fun textColor ->
                let textConfig =
                    {
                        Id = None
                        FontId = "test"
                        TextColor = textColor
                        RawText = ""
                        Text = ""
                        Width = 0f
                        MinWidth = 0f
                        Height = 0F
                    }
                
                let actual = validateText textConfig
                let expected =
                    validateColor "Text Color" textColor
                    |> List.ofSeq

                Expect.equal actual expected "text color"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testPropertyWithConfig invalidColorGenConfig "invalid color and font id" <| fun textColor ->
                let textConfig =
                    {
                        Id = None
                        FontId = ""
                        TextColor = textColor
                        RawText = ""
                        Text = ""
                        Width = 0f
                        MinWidth = 0f
                        Height = 0F
                    }
                
                let actual = validateText textConfig
                let expected =
                    [
                        ErrorMessage "Font Id can not be null"
                    ] @
                    (validateColor "Text Color" textColor
                    |> List.ofSeq
                    )

                Expect.equal actual expected "text color"
        ]
        testList "Image Config" [
            testCase "image id" <| fun _ ->
                let imageConfig =
                    {
                        Id = None
                        ImageId = "test"
                        CornerRadius = 
                            {
                                TopLeft = 0f
                                TopRight = 0f
                                BottomLeft = 0f
                                BottomRight = 0f
                            }
                        ImageTint = None
                        Width = 0f
                        Height = 0f
                    }
                
                let actual = validateImage imageConfig

                Expect.isEmpty actual "missing image id"
            testCase "image id - missing" <| fun _ ->
                let imageConfig =
                    {
                        Id = None
                        ImageId = ""
                        CornerRadius = 
                            {
                                TopLeft = 0f
                                TopRight = 0f
                                BottomLeft = 0f
                                BottomRight = 0f
                            }
                        ImageTint = None
                        Width = 0f
                        Height = 0f
                    }
                
                let actual = validateImage imageConfig

                let expected =
                    [
                        ErrorMessage "Image Id can not be null"
                    ]

                Expect.equal actual expected "missing image id"
            testPropertyWithConfig invalidColorGenConfig "image tint" <| fun tint ->
                let imageConfig =
                    {
                        Id = None
                        ImageId = "test"
                        CornerRadius = 
                            {
                                TopLeft = 0f
                                TopRight = 0f
                                BottomLeft = 0f
                                BottomRight = 0f
                            }
                        ImageTint = Some tint
                        Width = 0f
                        Height = 0f
                    }
                
                let actual = validateImage imageConfig

                let expected =
                    validateColor "Image Tint" tint
                    |> List.ofSeq

                Expect.equal actual expected "image tint"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "corner radius" <| fun tlNF trNF blNF brNF ->
                let tl = normalFloatTo32 tlNF
                let tr = normalFloatTo32 trNF
                let bl = normalFloatTo32 blNF
                let br = normalFloatTo32 brNF

                let imageConfig =
                    {
                        Id = None
                        ImageId = "test"
                        CornerRadius = 
                            {
                                TopLeft = tl
                                TopRight = tr
                                BottomLeft = bl
                                BottomRight = br
                            }
                        ImageTint = None
                        Width = 0f
                        Height = 0f
                    }
                
                let actual = validateImage imageConfig

                let expected =
                    validateCornerRadius imageConfig.CornerRadius
                    |> List.ofSeq

                Expect.equal actual expected "image corner radius"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "image width height" <| fun widthNF heightNF ->
                let width = normalFloatTo32 widthNF
                let height = normalFloatTo32 heightNF

                let imageConfig =
                    {
                        Id = None
                        ImageId = "test"
                        CornerRadius = 
                            {
                                TopLeft = 0f
                                TopRight = 0f
                                BottomLeft = 0f
                                BottomRight = 0f
                            }
                        ImageTint = None
                        Width = width
                        Height = height
                    }
                
                let actual = validateImage imageConfig

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected =
                    seq {
                        if width < 0f then yield ErrorMessage <| lessThanZeroMsg "Image Width"
                        if height < 0f then yield ErrorMessage <| lessThanZeroMsg "Image Height"
                    }
                    |> List.ofSeq

                Expect.equal actual expected "Image Width and Height"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]

        testList "Padding" [
            testProperty "padding" <| fun l t r b ->

                let padding =
                    {
                        Left = l;
                        Right = r;
                        Top = t;
                        Bottom = b;
                    }
                
                let actual = validatePadding padding

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = 
                    seq {
                        if l < 0us then yield ErrorMessage <| lessThanZeroMsg "Left Padding"
                        if t < 0us then yield ErrorMessage <| lessThanZeroMsg "Top Padding"
                        if r < 0us then yield ErrorMessage <| lessThanZeroMsg "Right Padding"
                        if b < 0us then yield ErrorMessage <| lessThanZeroMsg "Bottom Padding"
                    }
                
                Expect.sequenceContainsOrder actual expected "Padding"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Layout" [
            testProperty "aspect ratio" <| fun ratioNF ->
                let ratio = normalFloatTo32 ratioNF
                let layout =
                    {
                        Sizing = defaultSize
                        Direction = LeftToRight
                        Padding = emptyPadding
                        Gap = 0us
                        ChildAlignment = {
                            X = Left;
                            Y = Top;
                        }
                        AspectRatio = ratio
                    }
                
                let actual = validateLayout layout

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = 
                    seq {
                        if ratio < 0f then yield ErrorMessage <| lessThanZeroMsg "Aspect Ratio"
                    }
                
                Expect.sequenceContainsOrder actual expected "Aspect Ratio"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testProperty "gap" <| fun gap ->
                let layout =
                    {
                        Sizing = defaultSize
                        Direction = LeftToRight
                        Padding = emptyPadding
                        Gap = gap
                        ChildAlignment = {
                            X = Left;
                            Y = Top;
                        }
                        AspectRatio = 0f
                    }
                
                let actual = validateLayout layout

                let lessThanZeroMsg = sprintf "%s must be >= 0"
                let expected = 
                    seq {
                        if gap < 0us then yield ErrorMessage <| lessThanZeroMsg "Gap"
                    }
                
                Expect.sequenceContainsOrder actual expected "Gap"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
            testPropertyWithConfig layoutConfig "Sizing and Padding" <| fun size padding ->
                let layout =
                    {
                        Sizing = size
                        Direction = LeftToRight
                        Padding = padding
                        Gap = 0us;
                        ChildAlignment = {
                            X = Left
                            Y = Top
                        }
                        AspectRatio = 0f
                    }
                
                let actual = validateLayout layout

                let expected =
                    seq {
                        yield! validatePadding padding
                        yield! validateSize size
                    }
                
                Expect.sequenceContainsOrder actual expected "Sizing and Padding"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
        testList "Container Config" [
            testPropertyWithConfig containerArbsConfig "Container" <| fun layout borders cornerRadius floating ->
                let containerConfig =
                    {
                        Id = None;
                        Layout = layout;
                        BackgroundColor = None;
                        Borders = borders;
                        CornerRadius = cornerRadius;
                        ClipHorizontal = false;
                        ClipVertical = false;
                        Custom = None;
                        Floating = floating;
                        OnHover = None;
                        OnExit = None;
                        HoverAttributes = [];
                    }
                
                let actual = validateContainer containerConfig

                let expected =
                    seq {
                        yield! validateLayout layout
                        yield! validateBorders borders
                        yield! validateCornerRadius cornerRadius
                        yield! validateFloating floating
                    }
                    |> List.ofSeq
                
                Expect.equal actual expected "Container"
                if Seq.isEmpty expected then Expect.isEmpty actual "no errors"
        ]
    ]