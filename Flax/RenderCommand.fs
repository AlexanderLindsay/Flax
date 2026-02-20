module Flax.RenderCommands

open Flax.Attributes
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
        Borders: BorderData
    }
and BorderData =
    {
        Left: BorderSide option;
        Right: BorderSide option;
        Top: BorderSide option;
        Bottom: BorderSide option;
    }
and BorderSide =
    {
        Color: Color;
        Width: float32;
    }
and TextData =
    {
        Text: string
        FontId: string
        TextColor: Color
    }

let getBorderSide (side: ContainerBorderSide) =
    {
        Width = float32 side.Width;
        Color = side.Color;
    }

let getBorderData (borders: ContainerBorders) = 
    {
        Left = borders.Left
            |> Option.map getBorderSide
        Right = borders.Right
            |> Option.map getBorderSide
        Top = borders.Top
            |> Option.map getBorderSide
        Bottom = borders.Bottom
            |> Option.map getBorderSide
    }

let rec elementToRenderCommand (x: float32, y: float32) (element: Element) tree =
    match element.ElementType with
    | Container container ->
        let layout = container.Layout
        let padding = layout.Padding
        match layout.Direction with
        | TopToBottom ->
            let childX = x + float32 padding.Left
            let (y', renderChildren) =
                tree
                |> ElementTree.getChildElementIds element.ElementId
                |> List.choose (fun id ->
                    ElementTree.getElement tree id
                )
                |> List.sortBy (fun e -> e.ElementId.SequenceNumber)
                |> List.fold (fun (cy, prev) child -> 
                    let (_, cy', commands') = elementToRenderCommand (childX, cy) child tree
                    (cy + child.Dimensions.Height + float32 layout.Gap, [
                        yield! prev
                        yield! commands'
                    ])
                ) (y + float32 padding.Top, [])
            let finalX = childX + float32 padding.Right
            let finalY = y
            finalX, finalY, [
                {
                    RenderType = Rectangle { BackgroundColor = container.BackgroundColor; Borders = getBorderData container.Borders }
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
        | LeftToRight ->
            let childY = y + float32 padding.Top
            let (x', renderChildren) =
                tree
                |> ElementTree.getChildElementIds element.ElementId
                |> List.choose (fun id ->
                    ElementTree.getElement tree id
                )
                |> List.sortBy (fun e -> e.ElementId.SequenceNumber)
                |> List.fold (fun (cx, prev) child -> 
                    let (cx', _, commands') = elementToRenderCommand (cx, childY) child tree
                    (cx + child.Dimensions.Width + float32 layout.Gap, [
                        yield! prev
                        yield! commands'
                    ])
                ) (x + float32 padding.Left, [])
            let finalX = x
            let finalY = childY + float32 padding.Bottom
            finalX, finalY, [
                {
                    RenderType = Rectangle { BackgroundColor = container.BackgroundColor; Borders = getBorderData container.Borders }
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
