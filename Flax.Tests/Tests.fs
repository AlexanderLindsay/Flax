module Tests

open Xunit
open FsUnit
open Flax.Attributes
open Flax.Element
open Flax.ElementContext
open Flax.ElementBuilder

let emptyElement seqNum =
    {
        SequenceNumber = seqNum;
        Id = 0;
        Children = []
    }

let setId id element : Element =
    { element with Id = id }

let setStringId id element =
    id
    |> buildId
    |> setId 
    <| element

let addChildElement child parent =
    let child' = 
        match child.Id with
        | 0 ->
            buildChildId parent.Id parent.Children.Length
            |> setId
            <| child
        | _ -> child
    { parent with
        Children = child' :: parent.Children
    }

[<Fact>]
let ``Element Context - No Elements`` () =
    let ec = ElementContext ()
    let elements = ec.Close ()

    elements
    |> should haveLength 0

[<Fact>]
let ``Element Context - One Element`` () =
    let ec = ElementContext ()
    ec.OpenElement emptyConfig
    ec.CloseElement ()
    let elements = ec.Close ()

    elements
    |> should haveLength 1

    let actual = 
        elements
        |> List.head
    
    let expected = 
        emptyElement 0
        |> setId (buildChildId 0 0)
    
    actual
    |> should equal expected

[<Fact>]
let ``Element Context - Nested Element`` () =
    let ec = ElementContext ()
    ec.OpenElement emptyConfig
    ec.OpenElement emptyConfig
    ec.CloseElement ()
    ec.CloseElement ()
    let elements = ec.Close ()

    elements
    |> should haveLength 1

    let actual = 
        elements
        |> List.head
    
    let expected = 
        emptyElement 0
        |> setId (buildChildId 0 0)
        |> addChildElement (emptyElement 1)
    
    actual
    |> should equal expected

[<Fact>]
let ``Element Builder - One Element`` () =
    let ec = ElementContext ()

    flax [] {
        flax []
    } |> build ec

    let elements = ec.Close ()

    elements
    |> should haveLength 1

    let root = 
        elements
        |> List.head
    
    let expected = 
        emptyElement 0
        |> setId (buildChildId 0 0)
        |> addChildElement (emptyElement 1)
    
    root
    |> should equal expected

[<Fact>]
let ``Element Builder - One Element With Ids`` () =
    let ec = ElementContext ()

    flax [ attrs.id "Root" ] {
        flax [ attrs.id "Child" ]
    } |> build ec

    let elements = ec.Close ()

    elements
    |> should haveLength 1

    let root = 
        elements
        |> List.head
    
    let expected = 
        emptyElement 0
        |> setId (buildId "Root")
        |> addChildElement (
            emptyElement 1 
            |> setId (buildId "Child")
        )
    
    root
    |> should equal expected

[<Fact>]
let ``SizingBuilder - Set Width`` () =
    let actual = 
        size {
            Width (fit 1f 2f)
        }
    
    let expected = {
        Width = Fit (1f, 2f)
        Height = Fit (0f, floatMax)
    }

    actual
    |> should equal expected

[<Fact>]
let ``SizingBuilder - Set Height`` () =
    let actual = 
        size {
            Height (fit 1f 2f)
        }
    
    let expected = {
        Width = Fit (0f, floatMax)
        Height = Fit (1f, 2f)
    }

    actual
    |> should equal expected

[<Fact>]
let ``SizingBuilder - Grow and Fixed`` () =
    let actual = 
        size {
            Width (grow 1f 2f)
            Height (fixedSize 2f)
        }
    
    let expected = {
        Width = Grow (1f, 2f)
        Height = Fixed 2f
    }

    actual
    |> should equal expected

[<Fact>]
let ``SizingBuilder - Grow and Percent`` () =
    let actual = 
        size {
            Width (growo None (Some 3f))
            Height (percent 50f)
        }
    
    let expected = {
        Width = Grow (0f, 3f)
        Height = Percent 50f
    }

    actual
    |> should equal expected