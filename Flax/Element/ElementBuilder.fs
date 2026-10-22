module Flax.ElementBuilder

open Attributes.Configs
open ElementContext
open Flax.Attributes.Funcs

type Node = delegate of ElementContext -> unit

let empty = Node (fun ec -> ())

//define a computation expression for building flax elements
type ElementBuilder (elementConfig: ContainerElementConfig) =

    member _.Config = elementConfig

    member inline this.Zero() = empty

    member inline this.Yield([<InlineIfLambda>] n: Node) = n

    member inline this.Yield(b: ElementBuilder) =
        Node (fun ec ->
            ec.OpenElement b.Config
            ec.CloseElement ()
        )
    
    member inline this.Run([<InlineIfLambda>] children: Node) : Node =
        Node (fun ec ->
            ec.OpenElement this.Config
            children.Invoke ec
            ec.CloseElement()
        )
    
    member inline this.Combine([<InlineIfLambda>] x1: Node, [<InlineIfLambda>] x2: Node) =
        Node (fun ec ->
            x1.Invoke ec
            x2.Invoke ec
        )

    member inline this.Delay([<InlineIfLambda>] n: unit -> Node) = n()

///anonymous flax container
let flaxA attrs = 
    attrs
    |> buildContainerConfig
    |> ElementBuilder

let flax name attrs =
    Attributes.Setup.attrs.id name :: attrs
    |> buildContainerConfig
    |> ElementBuilder

let flaxText attrs text =
    let config = 
        attrs
        |> buildTextConfig
    Node (fun ec ->
        ec.TextElement config text
    )

let flaxImage attrs image =
    let config =
        attrs
        |> buildImageConfig image
    Node (fun ec ->
        ec.ImageElement config
    )

let flaxScrollbar elementId (buildScrollbar: ElementContextModels.ElementScrollOffset option -> Node) =
    Node (fun ec ->
        let scrollbarData =
            ec.GetScrollData elementId
        
        let nestedNode = buildScrollbar scrollbarData
        nestedNode.Invoke ec
    )

let build (elementContext: ElementContext) (x,y) ShowDebug (node: Node) =
    elementContext.Open ShowDebug

    node.Invoke elementContext

    elementContext.Close (x,y)