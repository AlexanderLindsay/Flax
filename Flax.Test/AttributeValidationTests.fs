module Tests.Flax.Attributes.Validation

open Expecto
open Flax.Attributes.Configs
open Flax.Attributes.Validation

[<Tests>]
let flaxAttributeValidationTests =
    testList "attribute validation" [
        testCase "red less than zero | -200" <| fun _ ->
            let label = "test"
            let r = -200
            let msg = sprintf "%s must be => 0" (label + ".Red")
            let color = Flax.ColorModule.color r 0 0 0

            let actual = validateColor label color
            let expected = seq { ErrorMessage msg }

            Expect.sequenceContainsOrder actual expected "should create error message"
        testCase "red less than zero | -1" <| fun _ ->
            let label = "test"
            let r = -1
            let msg = sprintf "%s must be => 0" (label + ".Red")
            let color = Flax.ColorModule.color r 0 0 0

            let actual = validateColor label color
            let expected = seq { ErrorMessage msg }

            Expect.sequenceContainsOrder actual expected "should create error message"
        testCase "green less than zero | -1" <| fun _ ->
            let label = "test"
            let g = -1
            let msg = sprintf "%s must be => 0" (label + ".Green")
            let color = Flax.ColorModule.color 0 g 0 0

            let actual = validateColor label color
            let expected = seq { ErrorMessage msg }

            Expect.sequenceContainsOrder actual expected "should create error message"
        testCase "blue less than zero | -1" <| fun _ ->
            let label = "test"
            let b = -1
            let msg = sprintf "%s must be => 0" (label + ".Blue")
            let color = Flax.ColorModule.color 0 0 b 0

            let actual = validateColor label color
            let expected = seq { ErrorMessage msg }

            Expect.sequenceContainsOrder actual expected "should create error message"
        testCase "alpha less than zero | -1" <| fun _ ->
            let label = "test"
            let a = -1
            let msg = sprintf "%s must be => 0" (label + ".Alpha")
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