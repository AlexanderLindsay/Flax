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
    }

let rec elementToRenderCommand (x: float32, y: float32) (element: Element) =
    match element.ElementType with
    | Container container ->
        let layout = container.Config.Layout
        let padding = layout.Padding
        let (x', y', renderChildren) =
            container.Children
                |> List.fold (fun (cx, cy, prev) child -> 
                    let (cx', cy', commands') = elementToRenderCommand (cx, cy) child
                    (cx' + child.Width + float32 layout.Gap, cy', [
                        yield! prev
                        yield! commands'
                    ])
                ) (x + float32 padding.Left, y + float32 padding.Top, [])
        let finalX = x
        let finalY = y' + float32 padding.Bottom
        finalX, finalY, [
            {
                RenderType = Rectangle { BackgroundColor = container.BackgroundColor }
                Id = element.Id
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Width
                    Height = element.Height
                }
            }
            yield! renderChildren
        ]
    | TextElement txt ->
        x, y, [
            {
                RenderType = Text { Text = txt.Text; FontId = txt.FontId }
                Id = element.Id
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Width
                    Height = element.Height
                }
            }
        ]


let buildRenderCommands (x,y) elements=
    let _,_,commands = 
        elements
        |> List.fold (fun (cx, cy, prev) element -> 
            let (cx', cy', commands') = elementToRenderCommand (cx, cy) element
            (cx', cy', [
                yield! prev
                yield! commands'
            ])
        ) (x, y, [])
    commands
