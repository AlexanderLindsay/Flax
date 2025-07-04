module Flax.ElementTree

open System.Collections.Generic

open Element

type ElementTree =
    {
        Root: ElementId;
        Nodes: Map<ElementId, Element>;
        Connections: Map<ElementId, ElementId list>;
    }

let addElement element tree =
    { tree with
        Nodes = Map.add element.ElementId element tree.Nodes
    }

let createTree root =
    {
        Root = root.ElementId;
        Nodes = Map.empty;
        Connections = Map.empty;
    }
    |> addElement root

let addConnection parentId childId tree =
    let connections' = 
        tree.Connections
        |> Map.change parentId (fun children ->
            children
            |> Option.map (fun c ->
                childId :: c
            )
            |> Option.defaultValue [childId]
            |> Some
        )
    { tree with
        Connections = connections'
    }

let addChildElement parentId element tree =
    tree
    |> addElement element
    |> addConnection parentId element.ElementId

let getChildElementIds parentId tree =
    tree.Connections
    |> Map.tryFind parentId
    |> Option.defaultValue []

let getElement tree elementId =
    tree.Nodes
    |> Map.tryFind elementId

let updateElement elementId update tree =
    { tree with
        Nodes = 
            tree.Nodes
            |> Map.change elementId (Option.map (update tree))
    }

// https://red-green-rewrite.github.io/2018/03/10/Saving-New-York-with-F-Bloxorz-and-John-McClane/
let rec breadthFirstSearch tree =
    let queue = Queue [tree.Root]
    let visited = HashSet()

    let toId (elementId: ElementId) = elementId
    let visit (elementId: ElementId) = 
        getChildElementIds elementId tree
        |> Seq.ofList
    let enqueue = queue.Enqueue
    let dequeue = queue.Dequeue
    let isEmpty (q: Queue<'T>) = q.Count = 0
    let mark = toId >> visited.Add >> ignore
    let test = toId >> visited.Contains >> not

    seq {
        while not (isEmpty queue) do
            let current = dequeue ()
            mark current
            yield current
            current
            |> visit
            |> Seq.filter test
            |> Seq.iter enqueue
    }