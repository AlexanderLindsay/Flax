module Flax.Element
open Attributes

type ElementId = int

type Element =
    {
        SequenceNumber: int
        Id: ElementId
        Children: Element list
        Config: ElementConfig
        Width: float32
        Height: float32
    }

let element config sequenceNumber id =
    {
        SequenceNumber = sequenceNumber;
        Id = id
        Children = []
        Config = config
        Width = 0f
        Height = 0f
    }

let buildId (id: string) : ElementId =
    id.GetHashCode()

let buildChildId (parentId: int) (index: int) : ElementId =
    System.HashCode.Combine(parentId, index) + 1