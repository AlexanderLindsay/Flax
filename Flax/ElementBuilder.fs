module Flax.ElementBuilder

open ElementContext

type Node = delegate of ElementContext -> unit

let empty = Node (fun ec -> ())

type ElementBuilder () =

    member inline this.Zero() = empty
    member inline this.Yield([<InlineIfLambda>] n: Node) = n

    member inline this.Yield(b: ElementBuilder) =
        Node (fun ec ->
            ec.OpenElement ()
            ec.CloseElement ()
        )

    member inline this.Run([<InlineIfLambda>] children: Node) : Node =
        Node (fun ec ->
            ec.OpenElement ()
            children.Invoke(ec)
            ec.CloseElement()
        )
    
    member inline this.Combine([<InlineIfLambda>] x1: Node, [<InlineIfLambda>] x2: Node) =
        Node (fun ec ->
            x2.Invoke(ec)
            x1.Invoke(ec)
        )

    member inline this.Delay([<InlineIfLambda>] n: unit -> Node) = n()

let flax = ElementBuilder ()

let build elementContext (node: Node) =
    node.Invoke elementContext