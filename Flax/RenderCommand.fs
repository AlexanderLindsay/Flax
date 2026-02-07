module Flax.RenderCommands

open Flax.Element
open Flax.ColorModule

type RenderCommand =
    {
        BoundingBox: BoundingBox
        RenderType: RenderCommandType
        Id: ElementId
    }
and BoundingBox = {
    X: float32
    Y: float32
    Width: float32
    Height: float32
}
and RenderCommandType
    = Rectangle of RectangleData
    | Text of TextData
and RectangleData =
    {
        BackgroundColor: Color
    }
and TextData =
    {
        Text: string
        FontId: string
        TextColor: Color
    }

let rec elementToRenderCommand (x: float32, y: float32) (element: Element) tree =
    match element.ElementType with
    | Container container ->
        let layout = container.Layout
        let padding = layout.Padding
        let (x', y', renderChildren) =
            tree
            |> ElementTree.getChildElementIds element.ElementId
            |> List.choose (fun id ->
                ElementTree.getElement tree id
            )
            |> List.sortBy (fun e -> e.ElementId.SequenceNumber)
            |> List.fold (fun (cx, cy, prev) child -> 
                let (cx', cy', commands') = elementToRenderCommand (cx, cy) child tree
                (cx' + child.Dimensions.Width + float32 layout.Gap, cy', [
                    yield! prev
                    yield! commands'
                ])
            ) (x + float32 padding.Left, y + float32 padding.Top, [])
        let finalX = x
        let finalY = y' + float32 padding.Bottom
        finalX, finalY, [
            {
                RenderType = Rectangle { BackgroundColor = container.BackgroundColor }
                Id = element.ElementId
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            }
            yield! renderChildren
        ]
    | TextElement txt ->
        x, y, [
            {
                RenderType = Text { Text = txt.Text; FontId = txt.FontId; TextColor = txt.TextColor }
                Id = element.ElementId
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            }
        ]


let buildRenderCommands (x,y) (tree: ElementTree.ElementTree) =
    tree.Root
    |> ElementTree.getElement tree
    |> Option.map (fun root ->
        let _,_,commands = 
            elementToRenderCommand (x,y) root tree
        commands
    )
    |> Option.defaultValue []
