module Flax.OpenElementFuncs

open Element
open FontMeasurement
open ElementTreeModule
open Helpers
open Attributes.Models
open Attributes.Configs
open Attributes.Validation
open ElementContextModels

let clampSize axis size =
    match axis with
    | Fit (minValue,maxValue) ->
        clamp minValue maxValue size
    | Grow (minValue, maxValue) ->
        clamp minValue maxValue size
    | Fixed value -> value
    | Percent _ ->
        0f

let clampWidth axis dimensions =
    { dimensions with
        ElementDimensions.Width = clampSize axis dimensions.Width
        MinWidth = clampSize axis dimensions.MinWidth
    }

let clampHeight axis dimensions =
    { dimensions with
        ElementDimensions.Height = clampSize axis dimensions.Height
        MinHeight = clampSize axis dimensions.MinHeight
    }
    
let setDimensions element dimensions = 
    { element with Dimensions = dimensions }

let buildGap gap elements = 
    let l = 
        elements
        |> List.length
    l * int gap
    |> float32

let noGap _ =
    0f

let getSizeAxisMax sizingAxis =
    match sizingAxis with
    | Percent _ -> 0f
    | Grow (_, m) -> m
    | Fit (_, m) -> m
    | Fixed f -> f

let getLayout element =
    match element.ElementType with
    | TextElement te ->
        {
            Sizing = {
                Width = fit te.MinWidth te.Width
                Height = fit te.Height te.Height
            }
            Direction = LeftToRight
            Padding = {
                Left = 0us; Right = 0us; Top = 0us; Bottom = 0us;
            }
            Gap = 0us
            ChildAlignment = {
                X = AlignmentX.Left;
                Y = AlignmentY.Top;
            }
            AspectRatio = 0f
        }
    | Container config ->
        config.Layout
    | ImageElement img ->
        {
            Sizing = {
                Width = fit img.Width img.Width
                Height = fit img.Height img.Height
            }
            Direction = LeftToRight;
            Padding = {
                Left = 0us; Right = 0us; Top = 0us; Bottom = 0us;
            }
            Gap = 0us;
            ChildAlignment = {
                X = AlignmentX.Left;
                Y = AlignmentY.Top;
            }
            AspectRatio = 0f
        }

let findDimensionsFromChildElements layout children topBottomPadding leftRightPadding =
    match layout.Direction with
    | LeftToRight ->
        let leftToRight =
            children
            |> List.fold (fun dim child -> 
                { dim with
                    ElementDimensions.Width = child.Dimensions.Width + dim.Width
                    MinWidth = child.Dimensions.MinWidth + dim.MinWidth
                    Height = max (child.Dimensions.Height + topBottomPadding) dim.Height
                    MinHeight = max (child.Dimensions.MinHeight + topBottomPadding) dim.MinHeight
                }
            ) (initWidthDimensions leftRightPadding)
        let childGap = float32 layout.Gap * (max (float32 children.Length - 1f) 0f)
        { leftToRight with 
            Width = leftToRight.Width + childGap
            MinWidth = leftToRight.MinWidth + childGap
        }
    | TopToBottom ->
        let topToBottom =
            children
            |> List.fold (fun dim child -> 
                { dim with
                    ElementDimensions.Height = child.Dimensions.Height + dim.Height
                    MinHeight = child.Dimensions.MinHeight + dim.MinHeight
                    Width = max (child.Dimensions.Width + leftRightPadding) dim.Width
                    MinWidth = max (child.Dimensions.MinWidth + leftRightPadding) dim.MinWidth
                }
            ) (initHeightDimensions topBottomPadding)
        let childGap = float32 layout.Gap * (max (float32 children.Length - 1f) 0f)
        { topToBottom with 
            Height = topToBottom.Height + childGap
            MinHeight = topToBottom.MinHeight + childGap
        }

let getPercentageOrGrow axis parentSize =
    match axis with
    | Percent pct ->
        parentSize
        |> Option.map (fun ps -> ps * pct)
        |> Option.defaultValue 0f
    | Grow _ ->
        parentSize
        |> Option.map (fun ps -> ps)
        |> Option.defaultValue 0f
    | _ -> 0f

let constructElementId state configId =
    let id = createId state.SequenceNumber configId
    id

let openContainerElement (elementConfig: ContainerElementConfig) (state: ElementContextState) =
    let id = constructElementId state elementConfig.Id

    let isHovered =
        state.PreviousLayout
        |> List.where (fun rc -> rc.Id = id)
        |> List.tryHead
        |> Option.map (fun rc ->
            checkInBox rc.BoundingBox state.PointerState.Position
        )
        |> Option.defaultValue false
    
    let elementConfig' =
        if isHovered then 
            elementConfig.HoverAttributes
            |> Attributes.Funcs.overrideContainerConfig elementConfig
        else elementConfig

    let messages =
        validateContainer elementConfig'
        |> List.map (fun cm -> id, cm)

    let element = Element.element elementConfig' id

    let scrollOffsets = 
        match elementConfig'.ClipHorizontal || elementConfig'.ClipVertical with
        | false -> state.ScrollOffsets
        | true ->
            state.ScrollOffsets
            |> Map.change id (fun existing ->
                existing
                |> Option.defaultValue {
                    Offset = vec 0f 0f;
                    ScrollContainerDimensions = element.Dimensions;
                    ContentDimensions = element.Dimensions;
                    ClipHorizontal = elementConfig'.ClipHorizontal;
                    ClipVertical = elementConfig'.ClipVertical;
                }
                |> Some
            )

    { state with
        OpenElements = element :: state.OpenElements
        SequenceNumber = state.SequenceNumber + 1
        ScrollOffsets = scrollOffsets
        Messages = state.Messages @ messages
    }

// distribute width or height depending on layout
// clamp values
let closeContainer (element: Element) (container: ContainerElementConfig) tree =
    let layout = container.Layout
    let leftRightPadding = float32 <| layout.Padding.Left + layout.Padding.Right
    let topBottomPadding = float32 <| layout.Padding.Top + layout.Padding.Bottom

    let children =
        tree
        |> getChildElementIds element.ElementId
        |> List.choose (fun id -> getElement tree id)
        //exclude floating elements
        |> List.choose (fun e ->
            match e.ElementType with
            | Container config ->
                if config.Floating.IsNone then Some e else None
            | _ -> Some e
        )

    let dimensions = 
        findDimensionsFromChildElements layout children topBottomPadding leftRightPadding

    dimensions
    |> clampWidth layout.Sizing.Width
    |> clampHeight layout.Sizing.Height
    |> setDimensions element

let closeElement (element: Element) tree =
    match element.ElementType with
    | TextElement _ -> element
    | ImageElement _ -> element
    | Container container ->
        closeContainer element container tree

let closeOpenElement state =
    let toClose, withoutToClose = pop state.OpenElements
    let parent, _ = pop withoutToClose

    let elementTree', openElements' =
        match toClose, parent with
        | Some c, Some p ->
            let tree' =
                state.Tree
                |> addChildElement p.ElementId c
                |> updateElement c.ElementId (fun t e ->
                    closeElement e t
                )
            (tree', withoutToClose)
        | Some c, None ->
            //if there are no parents, it should be the root and already exist in the tree
            let tree' =
                state.Tree
                |> updateElement c.ElementId (fun t e ->
                    closeElement e t
                )
            (tree', withoutToClose)
        | None, _ -> (state.Tree, withoutToClose)

    { state with
        Tree = elementTree'
        OpenElements = openElements'
    }

let closeOpenElements state =
    let mutable updatableState = 
        state

    while updatableState.OpenElements.Length > 0 do
        updatableState <- closeOpenElement updatableState
    
    updatableState

let addTextElement (config: TextElementConfig) text state =
    let id = constructElementId state config.Id
    let fontState, fontDim = measureFont state.FontState config.FontId config.WrapMode text

    let txtElement = Element.text config text id fontDim.Width fontDim.MinWidth fontDim.Height

    let state' = { state with FontState = fontState }

    let messages =
        validateText config
        |> List.map (fun cm -> id, cm)

    let parent, _ = pop state'.OpenElements
    match parent with
    | Some p ->
        let tree' =
            state'.Tree
            |> addChildElement p.ElementId txtElement
        { state' with
            Tree = tree';
            SequenceNumber = state.SequenceNumber + 1;
            Messages = state.Messages @ messages
        }
    | _ -> state'

let addImageElement (config: ImageElementConfig) state =
    let id = constructElementId state config.Id

    let imgElement = Element.image config id

    let messages =
        validateImage config
        |> List.map (fun cm -> id, cm)

    let parent, _ = pop state.OpenElements
    match parent with
    | Some p ->
        let tree' =
            state.Tree
            |> addChildElement p.ElementId imgElement
        { state with
            Tree = tree';
            SequenceNumber = state.SequenceNumber + 1;
            Messages = state.Messages @ messages
        }
    | _ -> state