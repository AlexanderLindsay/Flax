module Flax.Element

open Attributes

type ElementId = int

type ElementConfig =
    {
        Id: string option;
    }

let emptyConfig = 
    {
        Id = None;
    }

let buildConfig attributes =
    attributes
    |> List.fold (fun ec attribute-> 
        match attribute with
        | Id idString ->
            { ec with Id = Some idString }
        | _ -> ec
    ) emptyConfig

type Element =
    {
        SequenceNumber: int
        Id: ElementId
        Children: Element list
    }

let buildId (id: string) : ElementId =
    id.GetHashCode()

let buildChildId (parentId: int) (index: int) : ElementId =
    System.HashCode.Combine(parentId, index) + 1