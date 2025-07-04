module Tests

// open Xunit
// open FsUnit
// open Flax.Attributes
// open Flax.Element
// open Flax.ElementContext
// open Flax.ElementBuilder
// open Flax.FontMeasurement

// let emptyFontMeasurement fontId (text: string) =
//     fontDim (float32 text.Length) 0f

// let emptyElement seqNum =
//     let config = emptyConfig
//     element config seqNum 0

// let setId id element : Element =
//     { element with Id = id }

// let setWidth_test width (element: Element) =
//     { element with Dimensions.Width = width }

// let updateContainer updater element =
//     match element.ElementType with
//     | Container container -> 
//         let container' = updater container
//         { element with ElementType = Container container' }
//     | _ -> element

// let setConfigDirection direction (element: Element) =
//     element
//     |> updateContainer (fun c -> { c with Config.Layout.Direction = direction })

// let setConfigWidth width (element: Element) =
//     element
//     |> updateContainer (fun c -> { c with Config.Layout.Sizing.Width = width })

// let setHeight_test height (element: Element) =
//     { element with Dimensions.Height = height }

// let setConfigHeight height (element: Element) =
//     element
//     |> updateContainer (fun c -> { c with Config.Layout.Sizing.Height = height })

// let setStringId id element =
//     id
//     |> buildId
//     |> setId 
//     <| updateContainer (fun c -> { c with Config.Id = Some id }) element

// let addChildElement child parent =
//     parent
//     |> updateContainer (fun p -> 
//         let child' = 
//             match child.Id with
//             | 0 ->
//                 buildChildId parent.Id p.Children.Length
//                 |> setId
//                 <| child
//             | _ -> child
//         { p with
//             Children = child' :: p.Children |> List.sortBy (fun e -> e.SequenceNumber)
//         }
//     )

// [<Fact>]
// let ``Element Context - No Elements`` () =
//     let ec = ElementContext emptyFontMeasurement
//     let elements = ec.Close ()

//     elements
//     |> should haveLength 0

// [<Fact>]
// let ``Element Context - One Element`` () =
//     let ec = ElementContext emptyFontMeasurement
//     ec.OpenElement emptyConfig
//     ec.CloseElement ()
//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let actual = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setId (buildChildId 0 0)
    
//     actual
//     |> should equal expected

// [<Fact>]
// let ``Element Context - Nested Element`` () =
//     let ec = ElementContext emptyFontMeasurement
//     ec.OpenElement emptyConfig
//     ec.OpenElement emptyConfig
//     ec.CloseElement ()
//     ec.CloseElement ()
//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let actual = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setId (buildChildId 0 0)
//         |> addChildElement (emptyElement 1)
    
//     actual
//     |> should equal expected

// [<Fact>]
// let ``Element Builder - One Element`` () =
//     let ec = ElementContext emptyFontMeasurement

//     flax [] {
//         flax []
//     } |> build ec

//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let root = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setId (buildChildId 0 0)
//         |> addChildElement (emptyElement 1)
    
//     root
//     |> should equal expected

// [<Fact>]
// let ``Element Builder - One Element With Ids`` () =
//     let ec = ElementContext emptyFontMeasurement

//     flax [ attrs.id "Root" ] {
//         flax [ attrs.id "Child" ]
//     } |> build ec

//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let root = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setStringId "Root"
//         |> addChildElement (
//             emptyElement 1 
//             |> setStringId "Child"
//         )
    
//     root
//     |> should equal expected

// [<Fact>]
// let ``SizingBuilder - Set Width`` () =
//     let actual = 
//         size {
//             Width (fit 1f 2f)
//         }
    
//     let expected = Sizing {
//         Width = Fit (1f, 2f)
//         Height = Fit (0f, floatMax)
//     }

//     actual
//     |> should equal expected

// [<Fact>]
// let ``SizingBuilder - Set Height`` () =
//     let actual = 
//         size {
//             Height (fit 1f 2f)
//         }
    
//     let expected = Sizing {
//         Width = Fit (0f, floatMax)
//         Height = Fit (1f, 2f)
//     }

//     actual
//     |> should equal expected

// [<Fact>]
// let ``SizingBuilder - Grow and Fixed`` () =
//     let actual = 
//         size {
//             Width (grow 1f 2f)
//             Height (fixedSize 2f)
//         }
    
//     let expected = Sizing {
//         Width = Grow (1f, 2f)
//         Height = Fixed 2f
//     }

//     actual
//     |> should equal expected

// [<Fact>]
// let ``SizingBuilder - Grow and Percent`` () =
//     let actual = 
//         size {
//             Width (growo None (Some 3f))
//             Height (percent 50f)
//         }
    
//     let expected = Sizing {
//         Width = Grow (0f, 3f)
//         Height = Percent 50f
//     }

//     actual
//     |> should equal expected

// [<Fact>]
// let ``Simple Layout - Default Direction`` () =
//     let ec = ElementContext emptyFontMeasurement

//     flax [ attrs.id "Root"; ] {
//         flax [ 
//             attrs.id "Child-Wide"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 200f)
//                     Height (fixedSize 100f)
//                 }
//             ] 
//         ]
//         flax [ 
//             attrs.id "Child-Tall"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 100f)
//                     Height (fixedSize 200f)
//                 }
//             ] 
//         ]
//     } |> build ec

//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let root = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setStringId "Root"
//         |> setWidth_test 300f 
//         |> setHeight_test 200f 
//         |> addChildElement (
//             emptyElement 1 
//             |> setStringId "Child-Wide"
//             |> setWidth_test 200f 
//             |> setConfigWidth (Fixed 200f)
//             |> setHeight_test 100f 
//             |> setConfigHeight (Fixed 100f)
//         )
//         |> addChildElement (
//             emptyElement 2 
//             |> setStringId "Child-Tall"
//             |> setWidth_test 100f 
//             |> setConfigWidth (Fixed 100f)
//             |> setHeight_test 200f 
//             |> setConfigHeight (Fixed 200f)
//         )
    
//     root
//     |> should equal expected

// [<Fact>]
// let ``Simple Layout - LeftToRight Direction`` () =
//     let ec = ElementContext emptyFontMeasurement

//     flax [ attrs.id "Root"; attrs.layout [ Direction LeftToRight ] ] {
//         flax [ 
//             attrs.id "Child-Wide"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 200f)
//                     Height (fixedSize 100f)
//                 }
//             ] 
//         ]
//         flax [ 
//             attrs.id "Child-Tall"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 100f)
//                     Height (fixedSize 200f)
//                 }
//             ] 
//         ]
//     } |> build ec

//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let root = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setStringId "Root"
//         |> setWidth_test 300f 
//         |> setHeight_test 200f 
//         |> addChildElement (
//             emptyElement 1 
//             |> setStringId "Child-Wide"
//             |> setWidth_test 200f 
//             |> setConfigWidth (Fixed 200f)
//             |> setHeight_test 100f 
//             |> setConfigHeight (Fixed 100f)
//         )
//         |> addChildElement (
//             emptyElement 2 
//             |> setStringId "Child-Tall"
//             |> setWidth_test 100f 
//             |> setConfigWidth (Fixed 100f)
//             |> setHeight_test 200f 
//             |> setConfigHeight (Fixed 200f)
//         )
    
//     root
//     |> should equal expected

// [<Fact>]
// let ``Simple Layout - TopToBottom Direction`` () =
//     let ec = ElementContext emptyFontMeasurement

//     flax [ attrs.id "Root"; attrs.layout [ Direction TopToBottom ] ] {
//         flax [ 
//             attrs.id "Child-Wide"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 200f)
//                     Height (fixedSize 100f)
//                 }
//             ] 
//         ]
//         flax [ 
//             attrs.id "Child-Tall"; 
//             attrs.layout [
//                 size {
//                     Width (fixedSize 100f)
//                     Height (fixedSize 200f)
//                 }
//             ] 
//         ]
//     } |> build ec

//     let elements = ec.Close ()

//     elements
//     |> should haveLength 1

//     let root = 
//         elements
//         |> List.head
    
//     let expected = 
//         emptyElement 0
//         |> setStringId "Root"
//         |> setWidth_test 200f 
//         |> setHeight_test 300f 
//         |> setConfigDirection TopToBottom
//         |> addChildElement (
//             emptyElement 1 
//             |> setStringId "Child-Wide"
//             |> setWidth_test 200f 
//             |> setConfigWidth (Fixed 200f)
//             |> setHeight_test 100f 
//             |> setConfigHeight (Fixed 100f)
//         )
//         |> addChildElement (
//             emptyElement 2 
//             |> setStringId "Child-Tall"
//             |> setWidth_test 100f 
//             |> setConfigWidth (Fixed 100f)
//             |> setHeight_test 200f 
//             |> setConfigHeight (Fixed 200f)
//         )
    
//     root
//     |> should equal expected