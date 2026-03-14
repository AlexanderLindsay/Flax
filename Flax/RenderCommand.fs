module Flax.RenderCommands

open Flax.Element
open Flax.ColorModule
open ElementTreeModule
open Flax.Attributes.Model
open Flax.Attributes.Configs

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
    | Border of RenderBorderData
    | Image of RenderImage
and RectangleData =
    {
        BackgroundColor: Color
        CornerRadius: CornerRadius
    }
and RenderBorderData =
    {
        Borders: BorderData
        CornerRadius: CornerRadius
    }
and TextData =
    {
        Text: string
        FontId: string
        TextColor: Color
    }
and RenderImage =
    {
        ImageId: ImageId
        ImageTint: Color option
        CornerRadius: CornerRadius
    }

let calculateExtraSpace container element tree =
    let useWidth =
        match container.Layout.Direction with
        | LeftToRight -> true
        | TopToBottom -> false
    
    let children =
        tree
        |> getChildElementIds element.ElementId
        |> List.choose (fun id ->
            getElement tree id
        )
    
    let gapSize =
        children
        |> List.length
        |> (fun l -> (l - 1) * int container.Layout.Gap)
        |> float32

    let contentWidth, contentHeight = 
        children
        |> List.fold (fun (w,h) child ->
            if useWidth then
                w + child.Dimensions.Width, max h child.Dimensions.Height
            else
                max w child.Dimensions.Width, h + child.Dimensions.Height
        ) (0f, 0f)
    
    match useWidth with
    | true ->
        let es = (element.Dimensions.Width - (float32 container.Layout.Padding.Left + float32 container.Layout.Padding.Right) - contentWidth - gapSize)
        match container.Layout.ChildAlignment.X with
        | Left -> 0f
        | CenterX ->
            es / 2f
        | _ -> es
    | false ->
        let es = (element.Dimensions.Height - (float32 container.Layout.Padding.Top + float32 container.Layout.Padding.Bottom) - contentHeight - gapSize)
        match container.Layout.ChildAlignment.Y with
        | Top -> 0f
        | CenterY ->
            es / 2f
        | _ -> es

let renderContainer renderChild (x,y) container element tree =
    let layout = container.Layout
    let padding = layout.Padding

    let extraSpace = calculateExtraSpace container element tree

    match layout.Direction with
    | TopToBottom ->
        let childX = x + float32 padding.Left
        let (y', renderChildren) =
            tree
            |> getChildElementIds element.ElementId
            |> List.choose (fun id ->
                getElement tree id
            )
            |> List.sortBy (fun e -> e.ElementId.SequenceNumber)
            |> List.fold (fun (cy, prev) child -> 
                let whiteSpaceAroundChild = element.Dimensions.Width - (float32 padding.Left + float32 padding.Right) - child.Dimensions.Width
                let cx =
                    match layout.ChildAlignment.X with
                    | Left -> childX
                    | CenterX -> childX + whiteSpaceAroundChild / 2f
                    | Right -> childX + whiteSpaceAroundChild
                let (_, cy', commands') = renderChild (cx, cy) child tree false
                (cy + child.Dimensions.Height + float32 layout.Gap, [
                    yield! prev
                    yield! commands'
                ])
            ) (y + float32 padding.Top + extraSpace, [])
        let finalX = childX + float32 padding.Right
        let finalY = y

        let borderId = 
            element.ElementId.Name
            |> Option.map (fun n -> n + "_border")
            |> Option.defaultValue "_border"
            |> Some

        finalX, finalY, [
            {
                RenderType = Rectangle { 
                    BackgroundColor = container.BackgroundColor; 
                    CornerRadius = container.CornerRadius;
                }
                Id = element.ElementId
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            };
            {
                RenderType = Border { 
                    Borders = container.Borders;
                    CornerRadius = container.CornerRadius;
                }
                Id = { element.ElementId with Name = borderId };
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
            |> getChildElementIds element.ElementId
            |> List.choose (fun id ->
                getElement tree id
            )
            |> List.sortBy (fun e -> e.ElementId.SequenceNumber)
            |> List.fold (fun (cx, prev) child -> 
                let whiteSpaceAroundChild = element.Dimensions.Height - (float32 padding.Top + float32 padding.Bottom) - child.Dimensions.Height
                let cy =
                    match layout.ChildAlignment.Y with
                    | Top -> childY
                    | CenterY -> childY + whiteSpaceAroundChild / 2f
                    | Bottom -> childY + whiteSpaceAroundChild
                let (cx', _, commands') = renderChild (cx, cy) child tree false
                (cx + child.Dimensions.Width + float32 layout.Gap, [
                    yield! prev
                    yield! commands'
                ])
            ) (x + float32 padding.Left + extraSpace, [])
        let finalX = x
        let finalY = childY + float32 padding.Bottom

        let borderId = 
            element.ElementId.Name
            |> Option.map (fun n -> n + "_border")
            |> Option.defaultValue "_border"
            |> Some

        finalX, finalY, [
            {
                RenderType = Rectangle { 
                    BackgroundColor = container.BackgroundColor; 
                    CornerRadius = container.CornerRadius;
                }
                Id = element.ElementId
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            };
            {
                RenderType = Border { 
                    Borders = container.Borders;
                    CornerRadius = container.CornerRadius;
                }
                Id = { element.ElementId with Name = borderId };
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            }
            yield! renderChildren
        ]

let rec elementToRenderCommand (x: float32, y: float32) (element: Element) tree renderFloating =
    match element.ElementType with
    | Container container ->
        //skip floating
        if container.Floating.IsNone || renderFloating
        then renderContainer elementToRenderCommand (x,y) container element tree
        else x,y,[]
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
    | ImageElement img ->
        x, y, [
            {
                RenderType = Image { ImageId = img.ImageId; ImageTint = img.ImageTint; CornerRadius = img.CornerRadius }
                Id = element.ElementId
                BoundingBox = {
                    X = x
                    Y = y
                    Width = element.Dimensions.Width
                    Height = element.Dimensions.Height
                }
            }
        ]

let floatingElementsToRenderCommands (commands: RenderCommand list) tree =
    tree.Nodes
    |> Map.values
    |> List.ofSeq
    |> List.choose (fun element ->
        match element.ElementType with
        | Container config ->
            match config.Floating with
            | None -> None
            | Some floatingConfig ->
                Some (element, config, floatingConfig)
        | _ -> None
    )
    |> List.sortBy (fun (_, _, floatingConfig) ->
        floatingConfig.ZIndex
    )
    |> List.collect (fun (element, config, floatingConfig) ->
        (match floatingConfig.AttachTo with
        | Parent ->
            getParentId tree element.ElementId
            |> Option.bind (fun parentId -> 
                commands
                |> List.tryFind (fun command ->
                    command.Id = parentId
                )
            )
        | ElementWithId ->
            lookupElementId tree floatingConfig.ParentId
            |> Option.bind (fun parentId ->
                commands
                |> List.tryFind (fun command ->
                    command.Id = parentId
                )
            )
        | Root ->
            commands
            |> List.tryFind (fun command ->
                command.Id = tree.Root
            )
        )
        |> Option.map (fun command ->
            let (targetX, targetY) =
                match floatingConfig.AttachPointTarget with
                | LeftTop -> command.BoundingBox.X, command.BoundingBox.Y
                | LeftCenter -> command.BoundingBox.X, command.BoundingBox.Y + command.BoundingBox.Height / 2f
                | LeftBottom -> command.BoundingBox.X, command.BoundingBox.Y + command.BoundingBox.Height
                | CenterTop -> command.BoundingBox.X + command.BoundingBox.Width /2f, command.BoundingBox.Y
                | CenterCenter -> command.BoundingBox.X + command.BoundingBox.Width /2f, command.BoundingBox.Y + command.BoundingBox.Height / 2f
                | CenterBottom -> command.BoundingBox.X + command.BoundingBox.Width /2f, command.BoundingBox.Y + command.BoundingBox.Height
                | RightTop -> command.BoundingBox.X + command.BoundingBox.Width, command.BoundingBox.Y
                | RightCenter -> command.BoundingBox.X + command.BoundingBox.Width, command.BoundingBox.Y + command.BoundingBox.Height / 2f
                | RightBottom -> command.BoundingBox.X + command.BoundingBox.Width, command.BoundingBox.Y + command.BoundingBox.Height
            let (elementOffsetX, elementOffsetY) =
                match floatingConfig.AttachPointElement with
                | LeftTop -> 0f,0f
                | LeftCenter -> 0f,element.Dimensions.Height / 2f
                | LeftBottom -> 0f,element.Dimensions.Height
                | CenterTop -> element.Dimensions.Width / 2f,0f
                | CenterCenter -> element.Dimensions.Width / 2f,element.Dimensions.Height / 2f
                | CenterBottom -> element.Dimensions.Width / 2f,element.Dimensions.Height
                | RightTop -> element.Dimensions.Width,0f
                | RightCenter -> element.Dimensions.Width,element.Dimensions.Height / 2f
                | RightBottom -> element.Dimensions.Width,element.Dimensions.Height
            
            let offsetX, offsetY = floatingConfig.Offset.X, floatingConfig.Offset.Y

            let position = (targetX - elementOffsetX + offsetX, targetY - elementOffsetY + offsetY)

            let _,_, commands = elementToRenderCommand position element tree true
            commands
            |> List.map (fun c ->
                match c.Id = element.ElementId with
                | false -> c
                | true -> 
                    let box = 
                        { c.BoundingBox with
                            Width = c.BoundingBox.Width + floatingConfig.Expand.X;
                            Height = c.BoundingBox.Height + floatingConfig.Expand.Y;
                        }
                    { c with BoundingBox = box }
            )
        )
        |> Option.defaultValue []
    )

let buildRenderCommands (x,y) (tree: ElementTree) =
    tree.Root
    |> getElement tree
    |> Option.map (fun root ->
        let _,_,commands = 
            elementToRenderCommand (x,y) root tree false
        let floatingCommands =
            floatingElementsToRenderCommands commands tree
        
        floatingCommands
        |> List.append commands
    )
    |> Option.defaultValue []
