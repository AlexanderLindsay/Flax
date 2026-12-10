module Tests.Flax.Text

open Expecto

open Flax.FontMeasurement

[<Tests>]
let flaxTextTests =
    testList "Text" [
        testCase "test split into words" (fun () ->
            let toSplit = "   three four five  six"
            let expected = [" ";" ";" ";"three";" ";"four";" ";"five";" ";" ";"six"]
            let actual = splitTextIntoWords toSplit
            Expect.equal actual expected "split into words, with spaces"
        )
    ]