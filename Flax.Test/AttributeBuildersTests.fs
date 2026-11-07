module Tests.Flax.Attribute.Builders

open Expecto

open Flax.Attributes.Builders
open Flax.Attributes.Models
open Flax.Helpers
open Tests.Generators

let checkPaddingValues attribute expected =
    let actual =
        attribute
        |> function
        | Padding padding -> Some padding
        | _ -> None

    Expect.equal actual (Some expected) "Padding"

let createPaddingTest buildPadding expected =
    let pad = PaddingBuilder ()
    let padding = buildPadding pad

    Expect.isCase padding <@ fun _ -> Padding expected @> "should create padding attribute"
    checkPaddingValues padding expected

let createCornerRadiusTest buildRadius expected message =
    let cr = CornerRadiusBuilder id
    let actual = buildRadius cr

    Expect.equal actual expected message

let compareSizingAxis actual expected message =
    match actual, expected with
    | Fit (actualMin, actualMax), Fit (expectedMin, expectedMax) ->
        Expect.float32Close Accuracy.highf actualMin expectedMin ("min " + message)
        Expect.float32Close Accuracy.highf actualMax expectedMax ("max" + message)
    | Grow (actualMin, actualMax), Grow (expectedMin, expectedMax) ->
        Expect.float32Close Accuracy.highf actualMin expectedMin ("min" + message)
        Expect.float32Close Accuracy.highf actualMax expectedMax ("max" + message)
    | Fixed actual, Fixed expected ->
        Expect.float32Close Accuracy.highf actual expected ("fixed" + message)
    | Percent actual, Percent expected ->
        Expect.float32Close Accuracy.highf actual expected ("percent" + message)
    | a, b ->
        Expect.equal a b message

let checkSizingValues attribute expected =
    let actual =
        attribute
        |> function
        | Sizing sizing -> Some sizing
        | _ -> None
    
    Expect.isSome actual "Should be of Attribute type Sizing"
    compareSizingAxis actual.Value.Width expected.Width "width"
    compareSizingAxis actual.Value.Height expected.Height "height"

let createSizingTest buildSizing expected =
    let size = SizingBuilder ()
    let sizing = buildSizing size

    Expect.isCase sizing <@ fun _ -> Sizing expected @> "should create sizing attribute"
    checkSizingValues sizing expected

let createBorderTest buildBorder expected message =
    let builder = BorderBuilder ()
    let border = buildBorder builder

    Expect.isCase border <@ fun _ -> Borders expected @> "should create border attribute"

    let actual =
        border
        |> function
        | Borders borderData -> Some borderData
        | _ -> None
    Expect.equal actual (Some expected) message

[<Tests>]
let flaxAttributeBuildersTests =
    testList "Attribute Builders" [

        testList "padding" [
            testCase "padding-zero" <| fun _ ->
                let expected = {
                    Left = 0us;
                    Top = 0us;
                    Right = 0us;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { All 0us }) expected
            testProperty "All" <| fun all ->
                let expected = {
                    Left = all;
                    Top = all;
                    Right = all;
                    Bottom = all;
                }

                createPaddingTest (fun pad -> pad { All all }) expected
            testProperty "Left" <| fun left ->
                let expected = {
                    Left = left;
                    Top = 0us;
                    Right = 0us;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { Left left }) expected
            testProperty "Right" <| fun right ->
                let expected = {
                    Left = 0us;
                    Top = 0us;
                    Right = right;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { Right right }) expected
            testProperty "Top" <| fun top ->
                let expected = {
                    Left = 0us;
                    Top = top;
                    Right = 0us;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { Top top }) expected
            testProperty "Bottom" <| fun bot ->
                let expected = {
                    Left = 0us;
                    Top = 0us;
                    Right = 0us;
                    Bottom = bot;
                }

                createPaddingTest (fun pad -> pad { Bottom bot }) expected
            testProperty "X" <| fun x ->
                let expected = {
                    Left = x;
                    Top = 0us;
                    Right = x;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { X x }) expected
            testProperty "Y" <| fun y ->
                let expected = {
                    Left = 0us;
                    Top = y;
                    Right = 0us;
                    Bottom = y;
                }

                createPaddingTest (fun pad -> pad { Y y }) expected
            testProperty "XY" <| fun x y ->
                let expected = {
                    Left = x;
                    Top = y;
                    Right = x;
                    Bottom = y;
                }

                createPaddingTest (fun pad -> pad { X x; Y y }) expected
            testProperty "LeftTop" <| fun left top ->
                let expected = {
                    Left = left;
                    Top = top;
                    Right = 0us;
                    Bottom = 0us;
                }

                createPaddingTest (fun pad -> pad { Left left; Top top }) expected
            testProperty "RightBottom" <| fun right bottom ->
                let expected = {
                    Left = 0us;
                    Top = 0us;
                    Right = right;
                    Bottom = bottom;
                }

                createPaddingTest (fun pad -> pad { Right right; Bottom bottom }) expected
            testProperty "LeftTopRightBottom" <| fun left top right bottom ->
                let expected = {
                    Left = left;
                    Top = top;
                    Right = right;
                    Bottom = bottom;
                }

                createPaddingTest (fun pad -> pad { Left left; Top top; Right right; Bottom bottom }) expected
            testProperty "AllBase" <| fun all left ->
                let expected = {
                    Left = left;
                    Top = all;
                    Right = all;
                    Bottom = all;
                }

                createPaddingTest (fun pad -> pad { All all; Left left }) expected
            testProperty "AllOverride" <| fun all left ->
                let expected = {
                    Left = all;
                    Top = all;
                    Right = all;
                    Bottom = all;
                }

                createPaddingTest (fun pad -> pad { Left left; All all }) expected
        ]

        testList "sizing" [
            testPropertyWithConfig sizingConfig "Set Width Size" <| fun width ->
                let expected = {
                    Width = width
                    Height = Fit (0f, floatMax)
                }

                createSizingTest (fun size -> size { Width (width) }) expected
            testPropertyWithConfig sizingConfig "Set Height Size" <| fun height ->
                let expected = {
                    Width = Fit (0f, floatMax)
                    Height = height
                }

                createSizingTest (fun size -> size { Height height }) expected
            testPropertyWithConfig sizingConfig "Set Both" <| fun width height ->
                let expected = {
                    Width = width
                    Height = height
                }

                createSizingTest (fun size -> size { Width width; Height height }) expected
        ]

        testList "cornerRadius" [
            testProperty "Set Top Left" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = radius;
                        TopRight = 0f;
                        BottomLeft = 0f;
                        BottomRight = 0f;
                    }
                
                createCornerRadiusTest (fun r -> r { TopLeft radius }) expected "Top Left"
            testProperty "Set Top Right" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = 0f;
                        TopRight = radius;
                        BottomLeft = 0f;
                        BottomRight = 0f;
                    }
                
                createCornerRadiusTest (fun r -> r { TopRight radius }) expected "Top Right"
            testProperty "Set Bottom Left" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = 0f;
                        TopRight = 0f;
                        BottomLeft = radius;
                        BottomRight = 0f;
                    }
                
                createCornerRadiusTest (fun r -> r { BottomLeft radius }) expected "Bottom Left"
            testProperty "Set Bottom Right" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = 0f;
                        TopRight = 0f;
                        BottomLeft = 0f;
                        BottomRight = radius;
                    }
                
                createCornerRadiusTest (fun r -> r { BottomRight radius }) expected "Bottom Right"
            testProperty "Set All" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = radius;
                        TopRight = radius;
                        BottomLeft = radius;
                        BottomRight = radius;
                    }

                createCornerRadiusTest (fun r -> r { All radius }) expected "All"
            testProperty "Set Individual Corners" <| fun tlNf trNf blNf brNf ->
                let tl = normalFloatTo32 tlNf
                let tr = normalFloatTo32 trNf
                let bl = normalFloatTo32 blNf
                let br = normalFloatTo32 brNf

                let expected =
                    {
                        TopLeft = tl;
                        TopRight = tr;
                        BottomLeft = bl;
                        BottomRight = br;
                    }

                createCornerRadiusTest (fun r -> r { TopLeft tl; TopRight tr; BottomLeft bl; BottomRight br }) expected "Indivdual Corners"

            testProperty "Override" <| fun allNf trNf tr2Nf ->
                let all = normalFloatTo32 allNf
                let tr = normalFloatTo32 trNf
                let tr2 = normalFloatTo32 tr2Nf

                let expected =
                    {
                        TopLeft = all;
                        TopRight = tr2;
                        BottomLeft = all;
                        BottomRight = all;
                    }

                createCornerRadiusTest (fun r -> r { All all; TopRight tr; TopRight tr2; }) expected "Override"
                
            testProperty "Create Image Attribute" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = radius;
                        TopRight = radius;
                        BottomLeft = radius;
                        BottomRight = radius;
                    }
                    |> ImageAttributes.CornerRadius
                
                let cr = CornerRadiusBuilder ImageAttributes.CornerRadius
                let actual = cr { All radius }

                Expect.equal actual expected "Image Attribute Corner Radius"

            testProperty "Create Container Attribute" <| fun radiusNf ->
                let radius = normalFloatTo32 radiusNf
                let expected =
                    {
                        TopLeft = radius;
                        TopRight = radius;
                        BottomLeft = radius;
                        BottomRight = radius;
                    }
                
                let cr = CornerRadiusBuilder Attributes.CornerRadius
                let actual = cr { All radius }

                Expect.isCase actual <@ fun _ -> Attributes.CornerRadius expected @> "Attribute Corner Radius"
        ]

        testList "Borders" [
            testPropertyWithConfig colorGenConfig "color" <| fun color ->
                let expected = 
                    {
                        BorderColor = color
                        LeftBorder = 0us
                        RightBorder = 0us
                        TopBorder = 0us
                        BottomBorder = 0us
                    }
                
                createBorderTest (fun builder -> builder { Color color }) expected "Border Color"
            testProperty "Left" <| fun width ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = width
                        RightBorder = 0us
                        TopBorder = 0us
                        BottomBorder = 0us
                    }
                
                createBorderTest (fun builder -> builder { Left width }) expected "Left"
            testProperty "Right" <| fun width ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = 0us
                        RightBorder = width
                        TopBorder = 0us
                        BottomBorder = 0us
                    }
                
                createBorderTest (fun builder -> builder { Right width }) expected "Right"
            testProperty "Top" <| fun width ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = 0us
                        RightBorder = 0us
                        TopBorder = width
                        BottomBorder = 0us
                    }
                
                createBorderTest (fun builder -> builder { Top width }) expected "Top"
            testProperty "Bottom" <| fun width ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = 0us
                        RightBorder = 0us
                        TopBorder = 0us
                        BottomBorder = width
                    }
                
                createBorderTest (fun builder -> builder { Bottom width }) expected "Bottom"
            testProperty "All" <| fun width ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = width
                        RightBorder = width
                        TopBorder = width
                        BottomBorder = width
                    }
                
                createBorderTest (fun builder -> builder { All width }) expected "All"
            testPropertyWithConfig colorGenConfig "Each" <| fun color leftWidth rightWidth topWidth bottomWidth ->
                let expected = 
                    {
                        BorderColor = color
                        LeftBorder = leftWidth
                        RightBorder = rightWidth
                        TopBorder = topWidth
                        BottomBorder = bottomWidth
                    }
                
                createBorderTest (fun builder -> builder { 
                    Color color
                    Left leftWidth
                    Right rightWidth
                    Top topWidth
                    Bottom bottomWidth
                }) expected "Each"
            testProperty"Override Left" <| fun allWidth leftWidth ->
                let expected = 
                    {
                        BorderColor = Flax.ColorModule.Colors.Transparent;
                        LeftBorder = leftWidth
                        RightBorder = allWidth
                        TopBorder = allWidth
                        BottomBorder = allWidth
                    }
                
                createBorderTest (fun builder -> builder { All allWidth; Left leftWidth }) expected "Override Left"
        ]
    ]