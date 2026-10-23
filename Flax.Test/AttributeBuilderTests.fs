module Tests.Flax.Attributes

open Expecto

open Flax.Attributes.Builders
open Flax.Attributes.Models

let attributeToPadding attribute =
    match attribute with
    | Padding p -> Some p
    | _ -> None

let checkPaddingValues actual expected =
    let actualPadding =
        actual
        |> attributeToPadding
    Expect.equal actualPadding (Some expected) "Padding"

let createPaddingTest buildPadding expected =
    let pad = PaddingBuilder ()
    let padding = buildPadding pad

    Expect.isCase padding <@ fun _ -> Padding expected @> "should create padding attribute"
    checkPaddingValues padding expected

[<Tests>]
let flaxAttributeBuilderTests =
    testList "flaxAttributeBuilders" [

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
    ]