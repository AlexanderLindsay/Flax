module Flax.Bolero

type FlaxElement =
    {
        Id: FlaxElementId;
        Elements: FlaxElement list;
    }
and FlaxElementId = string

type TreeBuilder () =
    member this.OpenElement(id) = ()
    member this.CloseElement() = ()

type Node = delegate of TreeBuilder * int -> int
type Attr = delegate of TreeBuilder * int -> int

type FlaxElementBuilder () =

    member inline this.Yield([<InlineIfLambda>] n: Node) = n
    member inline this.Yield([<InlineIfLambda>] a: Attr) = a

    member inline this.Yield(b: FlaxElementBuilder) =
        Node (fun tb i ->
            tb.OpenElement(i)
            tb.CloseElement()
            i + 1
        )

    member inline this.Run([<InlineIfLambda>] children: Node) : Node =
        Node (fun tb i ->
            tb.OpenElement(i)
            let j = children.Invoke(tb, i + 1)
            tb.CloseElement()
            j
        )
    
    member inline this.Combine([<InlineIfLambda>] x1: Node, [<InlineIfLambda>] x2: Node) =
        Node (fun tb i ->
            x2.Invoke(tb, x1.Invoke(tb, i))
        )

    member inline this.Combine([<InlineIfLambda>] x1: Attr, [<InlineIfLambda>] x2: Attr) =
        Node (fun tb i ->
            x2.Invoke(tb, x1.Invoke(tb, i))
        )
    member inline this.Combine([<InlineIfLambda>] x1: Attr, [<InlineIfLambda>] x2: Node) =
        Node (fun tb i ->
            x2.Invoke(tb, x1.Invoke(tb, i))
        )
    
    member inline this.Delay([<InlineIfLambda>] n: unit -> Node) = n()