module Flax.Element

type ElementId = int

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