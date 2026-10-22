module Flax.ElementTreeModule

open System.Collections.Generic

open Element

type ElementTree =
    {
        Root: ElementId;
        IdsLookup: Map<string, ElementId>;
        Nodes: Map<ElementId, Element>;
        Connections: Map<ElementId, ElementId list>;
        Parents: Map<ElementId, ElementId>;
        Depth: Map<ElementId, int>;
    }

let updateIds elementId ids =
    match elementId.Name with
    | None -> ids
    | Some name ->
        ids
        |> Map.add name elementId

let addElement element depth tree =
    let ids =
        tree.IdsLookup
        |> updateIds element.ElementId

    { tree with
        IdsLookup = ids
        Nodes = Map.add element.ElementId element tree.Nodes
        Depth = Map.add element.ElementId depth tree.Depth
    }

let emptyTree =
    {
        Root = { SequenceNumber = 0; Name = None; }
        IdsLookup = Map.empty;
        Nodes = Map.empty;
        Connections = Map.empty;
        Parents = Map.empty;
        Depth = Map.empty;
    }

let createTree root =
    {
        Root = root.ElementId;
        IdsLookup = Map.empty;
        Nodes = Map.empty;
        Connections = Map.empty;
        Parents = Map.empty;
        Depth = Map.empty;
    }
    |> addElement root 0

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

    let parents' =
        tree.Parents
        |> Map.add childId parentId

    { tree with
        Connections = connections'
        Parents = parents'
    }

let addChildElement parentId element tree =
    let depth =
        tree.Depth
        |> Map.tryFind parentId
        |> Option.defaultValue 0
        |> (fun d -> d + 1)
    tree
    |> addElement element depth
    |> addConnection parentId element.ElementId

let getChildElementIds parentId tree =
    tree.Connections
    |> Map.tryFind parentId
    |> Option.defaultValue []

let getElement tree elementId =
    tree.Nodes
    |> Map.tryFind elementId

let getDepth tree elementId =
    tree.Depth
    |> Map.tryFind elementId
    |> Option.defaultValue 0

let lookupElementId tree name =
    tree.IdsLookup
    |> Map.tryFind name

let getParentId tree elementId =
    tree.Parents
    |> Map.tryFind elementId

let updateElement elementId update tree =
    { tree with
        Nodes = 
            tree.Nodes
            |> Map.change elementId (Option.map (update tree))
    }
    
let tap func arg = func arg; arg

// https://red-green-rewrite.github.io/2018/03/10/Saving-New-York-with-F-Bloxorz-and-John-McClane/
let breadthFirstSearch tree =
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

let rec dfs_traverse mark test fanout node =

    match node |> test with
    | true ->
        mark node
        seq {
            yield! node |> fanout |> Seq.collect (dfs_traverse mark test fanout)
            yield node
        }
    | false ->
        Seq.empty

let depthFirstSearch tree =
    let visited = HashSet()

    let toId (elementId: ElementId) = elementId

    let fanout (elementId: ElementId) = 
        getChildElementIds elementId tree
        |> Seq.ofList
    let mark = toId >> visited.Add >> ignore
    let test = toId >> visited.Contains >> not

    dfs_traverse mark test fanout tree.Root

let rec ft_traverse mark test fanout folder path state node =

    match node |> test with
    | true ->
        let children = fanout node
        let hasChildren = not <| Seq.isEmpty children

        let state', shouldFanout = folder path state node hasChildren
        mark node

        let path' = node :: path

        match shouldFanout with
        | false -> state'
        | true ->
            children
            |> Seq.fold (fun st node -> ft_traverse mark test fanout folder path' st node ) state'
    | false ->
        state

let foldTree folder initialState tree =
    let visited = HashSet()

    let toId (elementId: ElementId) = elementId

    let fanout (elementId: ElementId) = 
        getChildElementIds elementId tree
        |> Seq.ofList
    let mark = toId >> visited.Add >> ignore
    let test = toId >> visited.Contains >> not

    ft_traverse mark test fanout folder [] initialState tree.Root
