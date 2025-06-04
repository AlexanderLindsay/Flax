module Flax.ElementBuilder

open Attributes
open ElementContext

type Node = delegate of ElementContext -> unit

let empty = Node (fun ec -> ())

type ElementBuilder (attrs: Attributes list) =

    member _.Attrs = attrs

    member inline this.Zero() = empty

    member inline this.Yield([<InlineIfLambda>] n: Node) = n

    member inline this.Yield(b: ElementBuilder) =
        Node (fun ec ->
            ec.OpenElement b.Attrs
            ec.CloseElement ()
        )

    member inline this.Run([<InlineIfLambda>] children: Node) : Node =
        Node (fun ec ->
            ec.OpenElement this.Attrs
            children.Invoke ec
            ec.CloseElement()
        )
    
    member inline this.Combine([<InlineIfLambda>] x1: Node, [<InlineIfLambda>] x2: Node) =
        Node (fun ec ->
            x1.Invoke ec
            x2.Invoke ec
        )

    member inline this.Delay([<InlineIfLambda>] n: unit -> Node) = n()

let flax attrs = ElementBuilder attrs

let build elementContext (node: Node) =
    node.Invoke elementContext