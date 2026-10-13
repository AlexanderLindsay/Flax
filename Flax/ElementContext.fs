module Flax.ElementContext

open Element
open FontMeasurement
open ElementTreeModule
open RenderCommands
open Helpers
open Flax.Attributes.Models
open Flax.Attributes.Configs
open DebugModule
open Flax.Attributes.Setup

let DEBUG_WIDTH = 400f
let DEBUG_PROPERTIES_HEIGHT = 300f

type ElementContextState = {
    SequenceNumber: int;
    Tree: ElementTree;
    OpenElements: Element list;
    FontState: FontState;
    PointerState: PointerState;
    PreviousPointerState: PointerState;
    PreviousLayout: RenderCommand list;
    DebugState: DebugModel;
    Width: float32;
    Height: float32;
}

type ElementContextMessage
    = OpenElement of ContainerElementConfig
    | CloseElement
    | SetPointerState of PointerState
    | AddTextElement of TextElementConfig * string
    | AddImageElement of ImageElementConfig
    | GetElements of (float32*float32)*AsyncReplyChannel<RenderCommand list>
    | InitRoot of bool
    | DebugUpdate of DebugMessage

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

type AxisMethods =
    {
        AxisName: string
        GetSize: Element -> float32
        GetMinSize: Element -> float32
        GetPadding: LayoutConfig -> float32
        CheckAlongAxis: LayoutConfig -> bool
        GetSizeAxis: LayoutConfig -> SizingAxis
        UpdateElementSize: ElementTree -> ElementId -> float32 -> ElementTree
        IsClipped: Element -> bool
        IsClippedOffAxis: Element -> bool
    }

let rec shrink axis tree sizeToDistribute resizableElements =
    match sizeToDistribute < -epsilon && List.length resizableElements > 0 with
    | false ->
        tree, 0f, []
    | true ->
        let (largest, _, sizeToAdd) =
            resizableElements
            |> List.choose (getElement tree)
            |> List.fold (fun (largest, secondLargest, toAdd) element ->
                let elementSize = axis.GetSize element
                match elementSize with
                | es when withInEpsilon es largest ->
                    (largest, secondLargest, toAdd)
                | es when es > largest ->
                    (es, largest, toAdd)
                | es when es < largest ->
                    let second = max secondLargest es
                    (largest, second, second - largest)
                | _ ->
                    (largest, secondLargest, toAdd)
            ) (0f, 0f, sizeToDistribute)
        
        let sizeToAdd' = max sizeToAdd (sizeToDistribute / float32 resizableElements.Length)
        let (tree', resizableElements', delta) = 
            resizableElements
            |> List.choose (getElement tree)
            |> List.fold (fun (t, r, sizeDelta) element ->
                let minSize = axis.GetMinSize element
                let previousSize = axis.GetSize element
                let shouldAdjust = withInEpsilon previousSize largest 
                match shouldAdjust with
                | false -> (t, r, sizeDelta)
                | true ->
                    let adjusted = previousSize + sizeToAdd'
                    match adjusted <= minSize with
                    | false ->
                        axis.UpdateElementSize t element.ElementId adjusted, 
                        r,
                        sizeDelta + (adjusted - previousSize)
                    | true ->
                        axis.UpdateElementSize t element.ElementId minSize, 
                        List.where (fun (re: ElementId) -> re <> element.ElementId) r,
                        sizeDelta + (minSize - previousSize)
            ) (tree, resizableElements, 0f)
        let shrinkRemaining = sizeToDistribute - delta
        shrink axis tree' shrinkRemaining resizableElements'

let rec growElements axis tree sizeToDistribute resizableElements =
    match sizeToDistribute > epsilon && List.length resizableElements > 0 with
    | false ->
        tree, 0f, []
    | true ->
        let (smallest, _, sizeToAdd) = 
            resizableElements
            |> List.choose (getElement tree)
            |> List.fold (fun (smallest, secondSmallest, toAdd) element ->
                let elementSize = axis.GetSize element
                match elementSize with
                | es when withInEpsilon es smallest ->
                    (smallest, secondSmallest, toAdd)
                | es when es < smallest ->
                    (es, smallest, toAdd)
                | es when es > smallest ->
                    let second = min secondSmallest es
                    (smallest, second, second - smallest)
                | _ ->
                    (smallest, secondSmallest, toAdd)
            ) (floatMax, floatMax, sizeToDistribute)
        
        let sizeToAdd' = min sizeToAdd (sizeToDistribute / float32 resizableElements.Length)
        let (tree', resizableElements', delta) = 
            resizableElements
            |> List.choose (getElement tree)
            |> List.fold (fun (t, r, sizeDelta) element ->
                let maxSize = 
                    getLayout element
                    |> axis.GetSizeAxis
                    |> getSizeAxisMax
                let previousSize = axis.GetSize element
                let shouldAdjust = withInEpsilon previousSize smallest 
                match shouldAdjust with
                | false -> (t, r, sizeDelta)
                | true ->
                    let adjusted = previousSize + sizeToAdd'
                    match adjusted >= maxSize with
                    | false ->
                        axis.UpdateElementSize t element.ElementId adjusted, 
                        r, 
                        sizeDelta + (adjusted - previousSize)
                    | true ->
                        axis.UpdateElementSize t element.ElementId maxSize, 
                        List.where (fun (re: ElementId) -> re <> element.ElementId) r,
                        sizeDelta + (maxSize - previousSize)
            ) (tree, resizableElements, 0f)
        let shrinkRemaining = sizeToDistribute - delta
        shrink axis tree' shrinkRemaining resizableElements'

type GrowShrinkData =
    {
        Index: int;
        InnerContentSize: float32;
        GrowContainerCount: int;
        TotalPaddingAndGaps: float32;
        ResizableElements: ElementId list;
    }

let growAndShrink axis tree =
    tree
    |> updateElement tree.Root (fun _ root ->
        let layout = getLayout root
        let widthUpdate = 
            match layout.Sizing.Width with
            | Percent _ -> root
            | Grow (gMin, gMax) ->
                { root with Dimensions.Width = clamp gMin gMax root.Dimensions.Width }
            | Fit (fMin, fMax) ->
                { root with Dimensions.Width = clamp fMin fMax root.Dimensions.Width }
            | Fixed f ->
                { root with Dimensions.Width = clamp f f root.Dimensions.Width }
        match layout.Sizing.Height with
        | Percent _ -> widthUpdate
        | Grow (gMin, gMax) ->
            { widthUpdate with Dimensions.Height = clamp gMin gMax root.Dimensions.Height }
        | Fit (fMin, fMax) ->
            { widthUpdate with Dimensions.Height = clamp fMin fMax root.Dimensions.Height }
        | Fixed f ->
            { widthUpdate with Dimensions.Height = clamp f f root.Dimensions.Height }
    )
    |> breadthFirstSearch
    |> Seq.fold (fun currentTree parentId ->
        match getElement currentTree parentId with
        | None -> currentTree
        | Some parent ->
            let parentLayout = getLayout parent
            let parentPadding = axis.GetPadding parentLayout
            let sizingAlongAxis = axis.CheckAlongAxis parentLayout

            let parentSize = 
                (match parent.ElementType with
                | Container config -> 
                    config.Floating
                | _ -> None
                )
                |> Option.bind (fun floatingConfig ->
                    match floatingConfig.AttachTo with
                    | Parent ->
                        parent.ElementId
                        |> getParentId tree
                        |> Option.bind (getElement tree)
                    | ElementWithId ->
                        lookupElementId tree floatingConfig.ParentId
                        |> Option.bind (getElement tree)
                    | Root ->
                        getElement tree tree.Root
                )
                |> Option.map (fun p ->
                    axis.GetSize p
                )
                |> Option.bind (fun ps -> 
                    match (axis.GetSizeAxis parentLayout) with
                    | Percent pct -> 
                        ps * pct
                        |> Some
                    | Grow _ -> 
                        ps
                        |> Some
                    | _ -> None
                )
                |> Option.defaultValue (axis.GetSize parent)
            
            let currentTree' = axis.UpdateElementSize currentTree parentId parentSize

            let gap = 
                parentLayout.Gap
                |> float32
            
            let childElements =
                currentTree'
                |> getChildElementIds parent.ElementId
                // filter out floating elements from child element list
                // because they should not affect the size of the parent or other child elements layouts
                |> List.choose (fun id ->
                    let elementMaybe = getElement tree id
                    elementMaybe
                    |> Option.bind (fun element ->
                        match element.ElementType with
                        | Container config ->
                            if config.Floating.IsNone then Some element else None
                        | _ -> Some element
                    )
                )
            
            let growShrinkData = 
                childElements
                |> List.fold (fun acc child ->

                    let childLayout = getLayout child
                    let childSize = axis.GetSize child
                    let childSizeAxis = axis.GetSizeAxis childLayout

                    match sizingAlongAxis with
                    | true ->
                        let (sizeDelta, incrementGrowContainer, resizeable) =
                            match childSizeAxis with
                            | Percent _ ->
                                (0f, false, false)
                            | Grow _ ->
                                (childSize, true, true)
                            | Fit _ ->
                                (childSize, false, true)
                            | Fixed _ ->
                                (childSize, false, false)
                        { acc with
                            Index = acc.Index + 1
                            InnerContentSize = acc.InnerContentSize + sizeDelta + if acc.Index > 0 then gap else 0f;
                            GrowContainerCount = acc.GrowContainerCount + if incrementGrowContainer then 1 else 0;
                            TotalPaddingAndGaps = acc.TotalPaddingAndGaps + if acc.Index > 0 then gap else 0f;
                            ResizableElements = if resizeable then child.ElementId :: acc.ResizableElements else acc.ResizableElements;
                        }
                    | false ->
                        let resizable =
                            match childSizeAxis with
                            | Percent _ -> acc.ResizableElements
                            | Grow _ -> child.ElementId :: acc.ResizableElements
                            | Fit _ -> child.ElementId :: acc.ResizableElements
                            | Fixed _ -> acc.ResizableElements
                        { acc with
                            Index = acc.Index + 1;
                            InnerContentSize = max childSize acc.InnerContentSize;
                            ResizableElements = resizable;
                        }
                ) { Index = 0; InnerContentSize = 0f; GrowContainerCount = 0; TotalPaddingAndGaps = parentPadding; ResizableElements = []; }
            
            //expand percentage containers
            let (finalTree, innerContentSize) = 
                childElements
                |> List.fold (fun (t, innerContentSize) child ->
                    let childLayout = getLayout child
                    let childSizeAxis = axis.GetSizeAxis childLayout

                    match childSizeAxis with
                    | Percent percent ->
                        let childSize = (parentSize - growShrinkData.TotalPaddingAndGaps) * percent
                        let t' =
                            axis.UpdateElementSize t child.ElementId childSize
                        (t', innerContentSize + childSize)
                    | _ -> (t, innerContentSize)
                ) (currentTree', growShrinkData.InnerContentSize)
            
            let growShrinkData' = { growShrinkData with InnerContentSize = innerContentSize }

            match sizingAlongAxis with
            | false ->
                growShrinkData'.ResizableElements
                |> List.choose (getElement finalTree)
                |> List.fold (fun t child ->
                    let childLayout = getLayout child
                    let childSizeAxis = axis.GetSizeAxis childLayout
                    let minSize = axis.GetMinSize child
                    let childSize = axis.GetSize child
                    let maxSize = 
                        parentSize - parentPadding
                        |> fun ms ->
                            match axis.IsClippedOffAxis parent with
                            | true -> 
                                //scroll containers grow to size of inner content, not parent content
                                max growShrinkData'.InnerContentSize ms
                            | false -> ms

                    let growChildSize = 
                        match childSizeAxis with
                        | Grow (_, gMax) ->
                            min maxSize gMax
                        | _ -> childSize
                    
                    let childSize' =
                        clamp minSize maxSize growChildSize
                    
                    axis.UpdateElementSize t child.ElementId childSize'
                ) finalTree
            | true ->
                let sizeToDistribute = parentSize - parentPadding - innerContentSize;
                match sizeToDistribute < 0f with
                | true -> // not enough space - compress children
                    //skip if element is clipped in this direction
                    let isClipped = axis.IsClipped parent
                    match isClipped with
                    | true -> finalTree
                    | false ->
                        let (shrunkenTree, _, _) = shrink axis finalTree sizeToDistribute growShrinkData'.ResizableElements
                        shrunkenTree
                | false -> // distribute extra space
                    let elementsToGrow = 
                        growShrinkData'.ResizableElements
                        |> List.choose (getElement finalTree)
                        |> List.filter (fun element ->
                            let layout = getLayout element
                            let sizeAxis = axis.GetSizeAxis layout
                            match sizeAxis with
                            | Grow _ -> true
                            | _ -> false
                        )
                        |> List.map (fun element -> element.ElementId)
                    let (expandedTree, _, _) = growElements axis finalTree sizeToDistribute elementsToGrow
                    expandedTree
    ) tree

let growAndShrinkXAxis tree =
    let axis = {
        AxisName = "Width"
        GetSize = (fun e -> e.Dimensions.Width)
        GetMinSize = (fun e -> e.Dimensions.MinWidth)
        GetPadding = (fun l -> 
            l.Padding.Left + l.Padding.Right
            |> float32
        )
        CheckAlongAxis = (fun l ->
            match l.Direction with
            | LeftToRight -> true
            | TopToBottom -> false
        )
        GetSizeAxis = (fun l ->
            l.Sizing.Width
        )
        UpdateElementSize = (fun tree elementId size ->
            tree
            |> updateElement elementId (fun _ e ->
                { e with Dimensions.Width = size }
            )
        )
        IsClipped = (fun e ->
            match e.ElementType with
            | Container config -> config.ClipHorizontal
            | _ -> false
        )
        IsClippedOffAxis = (fun e ->
            match e.ElementType with
            | Container config -> config.ClipVertical
            | _ -> false
        )
    }
    growAndShrink axis tree

let growAndShrinkYAxis tree =
    let axis = {
        AxisName = "Height"
        GetSize = (fun e -> e.Dimensions.Height)
        GetMinSize = (fun e -> e.Dimensions.MinHeight)
        GetPadding = (fun l -> 
            l.Padding.Top + l.Padding.Bottom
            |> float32
        )
        CheckAlongAxis = (fun l ->
            match l.Direction with
            | LeftToRight -> false
            | TopToBottom -> true
        )
        GetSizeAxis = (fun l ->
            l.Sizing.Height
        )
        UpdateElementSize = (fun tree elementId size ->
            tree
            |> updateElement elementId (fun _ e ->
                { e with Dimensions.Height = size }
            )
        )
        IsClipped = (fun e ->
            match e.ElementType with
            | Container config -> config.ClipVertical
            | _ -> false
        )
        IsClippedOffAxis = (fun e ->
            match e.ElementType with
            | Container config -> config.ClipHorizontal
            | _ -> false
        )
    }
    growAndShrink axis tree

let wrapTextElements state =
    let (fontState, tree) = 
        state.Tree
        |> breadthFirstSearch
        |> Seq.fold (fun (fs, currentTree) elementId ->
            match getElement currentTree elementId with
            | None -> fs, currentTree
            | Some element -> 
                match element.ElementType with
                | Container _ -> fs, currentTree
                | ImageElement _ -> fs, currentTree
                | TextElement textElement ->
                    let width = element.Dimensions.Width
                    let (fs', height, wrappedText) = wrapText fs textElement.FontId textElement.Text width
                    let textElement' = { textElement with Text = wrappedText; Height = height }
                    let t = 
                        currentTree
                        |> updateElement elementId (fun t e ->
                            { e with ElementType = TextElement textElement'; Dimensions.Height = height; Dimensions.MinHeight = height }
                        )
                    fs', t
        ) (state.FontState, state.Tree)
    
    { state with Tree = tree; FontState = fontState }

let updateHeightsPerAspectRatio tree =
    tree
    |> breadthFirstSearch
    |> Seq.fold (fun currentTree elementId ->
        match getElement currentTree elementId with
        | None -> currentTree
        | Some element ->
            let layout = getLayout element
            match layout.AspectRatio with
            | 0f -> currentTree
            | r ->
                let height = (1f / r) * element.Dimensions.Width
                currentTree
                |> updateElement elementId (fun t e ->
                    { e with Dimensions.Height = height }
                )
    ) tree

let updateWidthsPerAspectRatio tree =
    tree
    |> breadthFirstSearch
    |> Seq.fold (fun currentTree elementId ->
        match getElement currentTree elementId with
        | None -> currentTree
        | Some element ->
            let layout = getLayout element
            match layout.AspectRatio with
            | 0f -> currentTree
            | r ->
                let width = r * element.Dimensions.Height
                currentTree
                |> updateElement elementId (fun t e ->
                    { e with Dimensions.Width = width }
                )
    ) tree

let propagateHeightsUpwards tree =
    tree
    |> depthFirstSearch
    |> Seq.fold (fun currentTree elementId ->
        match getElement currentTree elementId with
        | None -> currentTree
        | Some element ->
            //skip elements that are not containers with children
            let childIdCount = 
                getChildElementIds elementId currentTree
                |> List.length

            match childIdCount with
            | 0 -> currentTree
            | _ ->
                let layout = getLayout element

                let minHeight, maxHeight =
                    match layout.Sizing.Height with
                    | Fixed f -> f, f
                    | Grow (m, x) -> m, x
                    | Fit (m, x) -> m, x
                    | Percent p -> 0f, 0f

                match layout.Direction with
                | LeftToRight ->
                    let maxChildHeight = 
                        getChildElementIds elementId tree
                        |> Seq.choose (fun childId ->
                            getElement currentTree childId
                        )
                        |> Seq.map (fun childElement ->
                            float32 layout.Padding.Top + childElement.Dimensions.Height + float32 layout.Padding.Bottom
                        )
                        |> (fun s ->
                            if Seq.isEmpty s then Seq.ofList [0f] else s
                        )
                        |> Seq.max
                    currentTree
                    |> updateElement elementId (fun t e ->
                        let newHeight = max maxChildHeight e.Dimensions.Height
                        { e with Dimensions.Height = clamp minHeight maxHeight newHeight }
                    )
                | TopToBottom ->
                    let children = 
                        getChildElementIds elementId tree
                    let childHeights = 
                        children
                        |> Seq.choose (fun childId ->
                            getElement currentTree childId
                        )
                        |> Seq.map (fun childElement ->
                            float32 childElement.Dimensions.Height
                        )
                        |> Seq.sum
                    let gapSize =
                        children
                        |> Seq.length
                        |> max 0
                        |> fun c -> float32 c * float32 layout.Gap
                    let contentHeight = float32 layout.Padding.Top + float32 layout.Padding.Bottom + childHeights + gapSize
                    currentTree
                    |> updateElement elementId (fun t e ->
                        { e with Dimensions.Height = clamp minHeight maxHeight contentHeight }
                    )
    ) tree

let updateTree updater state =
    let tree = updater state.Tree
    { state with Tree = tree }

//steps for finalization
//* grow & shrink widths
//* wrap text
//* grow & shrink heights

let finalize state =
    state
    |> updateTree growAndShrinkXAxis
    |> wrapTextElements
    |> updateTree updateHeightsPerAspectRatio
    |> updateTree propagateHeightsUpwards
    |> updateTree growAndShrinkYAxis
    |> updateTree updateWidthsPerAspectRatio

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

let openContainerElement (elementConfig: ContainerElementConfig) state =
    let id = constructElementId state elementConfig.Id

    let element = Element.element elementConfig id

    { state with
        OpenElements = element :: state.OpenElements
        SequenceNumber = state.SequenceNumber + 1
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
            let tree' =
                state.Tree
                |> addElement c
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
    let fontState, fontDim = measureFont state.FontState config.FontId text

    let txtElement = Element.text config text id fontDim.Width fontDim.MinWidth fontDim.Height

    let state' = { state with FontState = fontState }

    let parent, _ = pop state'.OpenElements
    match parent with
    | Some p ->
        let tree' =
            state'.Tree
            |> addChildElement p.ElementId txtElement
        { state' with
            Tree = tree';
            SequenceNumber = state.SequenceNumber + 1;
        }
    | _ -> state'

let addImageElement (config: ImageElementConfig) state =
    let id = constructElementId state config.Id

    let imgElement = Element.image config id

    let parent, _ = pop state.OpenElements
    match parent with
    | Some p ->
        let tree' =
            state.Tree
            |> addChildElement p.ElementId imgElement
        { state with
            Tree = tree';
            SequenceNumber = state.SequenceNumber + 1;
        }
    | _ -> state

let checkIfHover state id =
    state.PreviousLayout
    |> List.tryFind (fun c -> c.Id = id)
    |> Option.map (fun rc ->
        checkInBox rc.BoundingBox state.PointerState.Position
    )
    |> Option.defaultValue false

let setWidth width elementConfig =
    { elementConfig with Layout.Sizing.Width = Fixed width }

let setHeight height elementConfig =
    { elementConfig with Layout.Sizing.Height = Fixed height }

let createRoot width height =
    let rootId = createId 0 <| Some "root"
    let rootConfig =
        emptyContainerConfig
        |> setWidth width
        |> setHeight height

    let root = element rootConfig rootId
    root

let handleDebugMessage message (state: ElementContextState)  =
    let debugState = updateDebugModel message state.DebugState
    { state with DebugState = debugState }

let renderDebugExpandCollapseButton post elementId hasChildren debugElementStates state =
    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.textColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let toggleExpand = (fun (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then post (DebugUpdate <| ToggleExpandElement elementId) else ()
    )

    let expandCollapseButtonConfigBase =
        [
            attrs.pad { All 5us }
            attrs.size { Width (fixedSize 15f); Height (fixedSize 18f);}
        ]
    
    let expandCollapseButtonConfig =
        expandCollapseButtonConfigBase @ [
            attrs.border {
                All (1us, DebugColors.borderColor)
            }
            attrs.onHover toggleExpand
        ]
        |> Attributes.Funcs.buildContainerConfig
    
    let squareConfig =
        [
            attrs.size { Width (fixedSize 5f); Height (fixedSize 5f)}
            attrs.backgroundColor DebugColors.borderColor
        ]
        |> Attributes.Funcs.buildContainerConfig
    
    let expandCollapseButtonConfigSquare =
        expandCollapseButtonConfigBase
        |> Attributes.Funcs.buildContainerConfig

    let buttonText = 
        debugElementStates
        |> Map.tryFind elementId
        |> Option.map (fun d -> if d.IsExpanded then "-" else "+")
        |> Option.defaultValue "-"

    match hasChildren with
    | false -> 
        state
        |> openContainerElement expandCollapseButtonConfigSquare
        |> openContainerElement squareConfig
        |> closeOpenElement
        |> closeOpenElement
    | true ->
        state
        |> openContainerElement expandCollapseButtonConfig
        |> addTextElement textConfig buttonText
        |> closeOpenElement

let elementToDebugRow (inbox: MailboxProcessor<ElementContextMessage>) state debugElementStates index depth hasChildren (element: Element) =
    let rowLeftPadding = 5us + (uint16 depth * 15us)
    let rowColor = if index % 2 = 0 then DebugColors.evenRowColor else DebugColors.oddRowColor
    let rowConfig = 
        [
            attrs.gap 10us
            attrs.pad { Left rowLeftPadding; Top 5us; Right 5us; Bottom 5us; }
            attrs.backgroundColor rowColor
            attrs.size {
                Width fillSpace
                Height (fixedSize 25f)
            }
        ]
        |> Attributes.Funcs.buildContainerConfig

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.textColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let setSelected = (fun (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then inbox.Post (DebugUpdate <| SelectElement element.ElementId) else ()
    )
    
    let rowLabelConfig = 
        [
            attrs.size { Width (growo None None)}
            attrs.pad { All 5us }
            attrs.onHover setSelected
        ]
        |> Attributes.Funcs.buildContainerConfig
    
    let label =
        element.ElementId.Name
        |> Option.defaultValue (sprintf "%d" element.ElementId.SequenceNumber)
    
    let addTextDetail = 
        match element.ElementType with
        | TextElement textData ->
            let textContainerConfig =
                [
                    attrs.pad { Left (rowLeftPadding + 20us); Top 5us; Right 5us; Bottom 5us; }
                    attrs.backgroundColor rowColor
                    attrs.size {
                        Width fillSpace
                    }
                ]
                |> Attributes.Funcs.buildContainerConfig
            fun s ->
                s
                |> openContainerElement textContainerConfig
                |> addTextElement textConfig (sprintf "\"%s\"" textData.RawText)
                |> closeOpenElement
        | _ -> id

    state
    |> openContainerElement rowConfig
    |> renderDebugExpandCollapseButton inbox.Post element.ElementId hasChildren debugElementStates
    |> openContainerElement rowLabelConfig
    |> addTextElement textConfig label
    |> closeOpenElement
    |> closeOpenElement
    |> addTextDetail

let createDebugElements inbox sourceTree (renderCommandsMap: Map<ElementId, RenderCommand>) debugState =

    let containerConfig =
        [
            attrs.size { 
                Width fillSpace; 
                Height (fixedSize (debugState.Height - DEBUG_PROPERTIES_HEIGHT))
            } 
            attrs.clipVertical
            attrs.direction TopToBottom
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let debugState' =
        debugState
        |> openContainerElement containerConfig

    let debugElementStates = debugState.DebugState.ElementStates
    let folder = (fun path p (id: ElementId) hasChildren ->
        let s, i = p
        let depth = List.length path
        let rc =
            renderCommandsMap
            |> Map.tryFind id
        let el =
            getElement sourceTree id
        
        let renderElementPair = 
            Option.map2 (fun r e -> r, e) rc el
        match renderElementPair with
        | None -> (s, i), false
        | Some rep ->
            let renderCommand, element = rep
            let s' =
                element
                |> elementToDebugRow inbox s debugElementStates i depth hasChildren
            let isExpanded =
                debugElementStates
                |> Map.tryFind id
                |> Option.map (fun d -> d.IsExpanded)
                |> Option.defaultValue true
            (s', i + 1), isExpanded
    )

    sourceTree
    |> foldTree folder (debugState', 0)
    |> fst
    |> closeOpenElement

let addDebugTitleRow title subtitle state =
    let containerConfig =
        [
            attrs.size { Width fillSpace }
            attrs.pad { All 5us }
            attrs.border { Bottom (1us, DebugColors.borderColor) }
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let subtitleContainerConfig =
        [
            attrs.size { Width (growo None None)}
            attrs.alignX Right
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.textColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let subtitleConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.subtitleColor
        ]
        |> Attributes.Funcs.buildTextConfig
    
    state
    |> openContainerElement containerConfig
    |> addTextElement textConfig title
    |> (fun s ->
        match subtitle with
        | None -> s
        | Some subtitleText ->
            s
            |> openContainerElement subtitleContainerConfig
            |> addTextElement subtitleConfig subtitleText
            |> closeOpenElement
    )
    |> closeOpenElement

let addDebugDetailRow title value state =
    match value with
    | None -> state
    | Some v ->
        let rowConfig =
            [
                attrs.size { Width fillSpace}
                attrs.pad { All 5us }
                attrs.gap 5us
            ]
            |> Attributes.Funcs.buildContainerConfig 

        let titleConfig =
            [
                attrs.alignX Right
            ]
            |> Attributes.Funcs.buildContainerConfig 

        let valueConfig =
            [
            ]
            |> Attributes.Funcs.buildContainerConfig 

        let textConfig =
            [
                txt.fontId "default"
                txt.fontColor DebugColors.textColor
            ]
            |> Attributes.Funcs.buildTextConfig
        
        state
        |> openContainerElement rowConfig
        |> openContainerElement titleConfig
        |> addTextElement textConfig title
        |> closeOpenElement
        |> openContainerElement valueConfig
        |> addTextElement textConfig v
        |> closeOpenElement
        |> closeOpenElement


let addDebugDetailSection renderCommandsMap tree state =
    let name = 
        state.DebugState.SelectedId
        |> Option.bind (fun id -> id.Name)
    
    let num =
        state.DebugState.SelectedId
        |> Option.map (fun id -> sprintf "%d" id.SequenceNumber)

    let sectionConfig =
        [
            attrs.id "debug details"
            attrs.size { 
                Width fillSpace
                Height (fixedSize DEBUG_PROPERTIES_HEIGHT)
            }
            attrs.clipVertical
            attrs.backgroundColor DebugColors.backgroundColor
            // attrs.attachTo Root
            // attrs.attachPointElement LeftBottom
            // attrs.attachPointTarget LeftBottom
            attrs.direction TopToBottom
            attrs.border { Top (1us, DebugColors.borderColor) }
            // attrs.ZIndex 1s
        ]
        |> Attributes.Funcs.buildContainerConfig 
    
    
    let boundingBox = 
        state.DebugState.SelectedId
        |> Option.bind (fun id -> 
            renderCommandsMap
            |> Map.tryFind id
        )
        |> Option.map (fun rc ->
            sprintf "%A" rc.BoundingBox
        )
    
    let layout =
        state.DebugState.SelectedId
        |> Option.bind (fun id -> 
            getElement tree id
        )
        |> Option.map (fun e ->
            let layout = getLayout e
            layout
        )
    
    let layoutDirection =
        layout
        |> Option.map (fun l ->
            sprintf "%A" l.Direction
        )
    
    let sizing = 
        layout
        |> Option.map (fun l ->
            sprintf "width: %A\nheight: %A" l.Sizing.Width l.Sizing.Height
        )

    let padding = 
        layout
        |> Option.map (fun l ->
            sprintf "%A" l.Padding
        )

    let gap = 
        layout
        |> Option.map (fun l ->
            sprintf "%A" l.Gap
        )

    let alignment = 
        layout
        |> Option.map (fun l ->
            sprintf "%A" l.ChildAlignment
        )
    
    state
    |> openContainerElement sectionConfig
    |> addDebugTitleRow "Layout Config" name
    |> addDebugDetailRow "Name" name
    |> addDebugDetailRow "Number" num
    |> addDebugDetailRow "Bounding Box" boundingBox
    |> addDebugDetailRow "Layout Direction" layoutDirection
    |> addDebugDetailRow "Sizing" sizing
    |> addDebugDetailRow "Padding" padding
    |> addDebugDetailRow "Gap" gap
    |> addDebugDetailRow "Alignment" alignment
    |> closeOpenElement

let createDebugSidebar inbox (state: ElementContextState) (renderCommands: RenderCommand list) =
    match state.DebugState.ShowDebug with
    | true ->
        let renderCommandsMap =
            renderCommands
            |> List.map (fun rc -> rc.Id, rc)
            |> Map.ofList
        
        let selectedRenderCommands =
            state.DebugState.SelectedId
            |> Option.bind (fun id ->
                renderCommandsMap
                |> Map.tryFind id
            )
            |> Option.map (fun rc ->
                let debugBorderInner = {
                    BorderColor = DebugModule.DebugColors.selectedDebugInnerColor
                    BorderWidth = 1us
                }
                let debugBorderOuter = {
                    BorderColor = DebugModule.DebugColors.selectedDebugOuterColor
                    BorderWidth = 3us
                }

                let cornerRadius = {
                    TopLeft = 0f
                    TopRight = 0f
                    BottomRight = 0f
                    BottomLeft = 0f
                }

                [
                    {
                        Id = { Name = Some <| Option.defaultValue "" rc.Id.Name + "_debugBorderOuter"; SequenceNumber = rc.Id.SequenceNumber };
                        BoundingBox = rc.BoundingBox;
                        RenderType = Border { 
                            Borders = {
                                LeftBorder = debugBorderOuter
                                RightBorder = debugBorderOuter
                                TopBorder = debugBorderOuter
                                BottomBorder = debugBorderOuter
                            };
                            CornerRadius = cornerRadius
                        }
                    }
                    {
                        Id = { Name = Some <| Option.defaultValue "" rc.Id.Name + "_debugBorderInner"; SequenceNumber = rc.Id.SequenceNumber };
                        BoundingBox = 
                            {
                                X = rc.BoundingBox.X + 1f
                                Y = rc.BoundingBox.Y + 1f
                                Width = rc.BoundingBox.Width - 2f
                                Height = rc.BoundingBox.Height - 2f
                            }
                        RenderType = Border { 
                            Borders = {
                                LeftBorder = debugBorderInner
                                RightBorder = debugBorderInner
                                TopBorder = debugBorderInner
                                BottomBorder = debugBorderInner
                            };
                            CornerRadius = cornerRadius
                        }
                    }
                ]
            )

        let debugSidebarId = createId state.SequenceNumber <| Some "debug_sidebar"

        let sidebarConfig = 
            [
                attrs.size {
                    Width (fixedSize DEBUG_WIDTH)
                    Height (fixedSize state.Height)
                }
                attrs.direction TopToBottom
                attrs.backgroundColor DebugColors.backgroundColor
            ]
            |> Attributes.Funcs.buildContainerConfig 

        let sidebar = 
            Element.element sidebarConfig debugSidebarId

        let debugState = 
            { state with
                SequenceNumber = state.SequenceNumber + 1;
                Tree = createTree sidebar;
                OpenElements = [sidebar];
            }
            |> addDebugTitleRow "Debug Tools" None
            |> createDebugElements inbox state.Tree renderCommandsMap
        
        let debugTree = 
            debugState
            |> addDebugDetailSection renderCommandsMap state.Tree
            |> closeOpenElements
            |> finalize
            |> (fun ds -> ds.Tree)
        
        state, Some debugTree, selectedRenderCommands

    | false ->
        state, None, None

let handleMouseState pointerState previousPointerState tree layout =
    layout
    |> List.where (fun rc ->
        match rc.RenderType with
        | Rectangle _ -> true
        | Text _ -> false
        | Border _ -> false
        | Image _ -> false
        | ScissorStart -> false
        | ScissorEnd -> false
        | CustomDisplay _ -> false
    )
    |> List.choose (fun rc ->
        let isHovered = checkInBox rc.BoundingBox pointerState.Position
        let wasHovered = checkInBox rc.BoundingBox previousPointerState.Position

        let result = isHovered, wasHovered, rc
        match isHovered, wasHovered with
        | true, _ -> Some result
        | false, true -> Some result
        | _ -> None
    )
    |> List.choose (fun (isHovered, wasHovered, rc) ->
        getElement tree rc.Id
        |> Option.bind (fun element ->
            match element.ElementType with
            | Container containerConfig ->
                (isHovered, wasHovered, element, containerConfig)
                |> Some
            | _ -> None
        )
    )
    |> List.sortByDescending (fun (_, _, element, containerConfig) ->
        containerConfig.Floating
        |> Option.map (fun f -> f.ZIndex)
        |> Option.defaultValue 0s
    )
    |> List.fold (fun handle (isHovered, wasHovered, element, containerConfig) ->

        match handle with
        | false -> handle
        | true ->
            if wasHovered && not isHovered then
                containerConfig.OnExit
                |> Option.iter (fun a -> a pointerState)

            match isHovered with
            | false -> handle
            | true ->
                containerConfig.OnHover
                |> Option.iter (fun a -> a pointerState)

                containerConfig.Floating
                |> Option.map (fun floatingConfig ->
                    match floatingConfig.CaptureMode with
                    | Passthrough -> true
                    | Capture -> false
                )
                |> Option.defaultValue true
    ) true
    |> ignore 

type ElementContext (measureFont, pointerState, width, height) =

    static let initElementContext measureFont pointerState width height=
        {
            Tree = emptyTree
            OpenElements = []
            SequenceNumber = 0
            FontState = initFontState measureFont
            PointerState = pointerState
            PreviousPointerState = pointerState
            PreviousLayout = []
            DebugState = initDebugState
            Width = width
            Height = height
        }

    static let updateElementContext inbox state msg =
        match msg with
        | InitRoot showDebug ->
            let width = if showDebug then state.Width - DEBUG_WIDTH else state.Width
            let root = createRoot width state.Height
            { state with
                Tree = createTree root
                OpenElements = [root];
                SequenceNumber = 1;
                DebugState.ShowDebug = showDebug;
            }
        | OpenElement elementConfig ->
            openContainerElement elementConfig state
        | CloseElement ->
            closeOpenElement state
        | SetPointerState ps ->
            { state with PointerState = ps; PreviousPointerState = state.PointerState }
        | AddTextElement (config: TextElementConfig, text) ->
            state
            |> addTextElement config text
        | AddImageElement (config: ImageElementConfig) ->
            state
            |> addImageElement config
        | DebugUpdate debugMessage ->
            state
            |> handleDebugMessage debugMessage
        | GetElements ((x,y), channel) ->

            let finalizedState = 
                closeOpenElements state
                |> finalize

            let layout =
                finalizedState.Tree
                |> buildRenderCommands (x,y)
            
            handleMouseState finalizedState.PointerState finalizedState.PreviousPointerState finalizedState.Tree layout

            let (finalState, debugSidebar, selectedBorder) = createDebugSidebar inbox finalizedState layout
            let debugLayoutCommands = 
                debugSidebar
                |> Option.map (buildRenderCommands (x + finalState.Width - DEBUG_WIDTH,y))
                |> Option.defaultValue []

            debugSidebar
            |> Option.iter (fun debugTree -> 
                handleMouseState finalizedState.PointerState finalizedState.PreviousPointerState debugTree debugLayoutCommands
            )
            
            let layoutWithDebug = 
                layout @ (Option.defaultValue [] selectedBorder)
                |> List.append debugLayoutCommands
            
            let clipStart = {
                Id = { Name = Some "root_clip_start"; SequenceNumber = 0 };
                RenderType = ScissorStart;
                BoundingBox = { X = x; Y = y; Width = finalState.Width; Height = finalState.Height };
            }

            let clipEnd = {
                Id = { Name = Some "root_clip_end"; SequenceNumber = 0 };
                RenderType = ScissorEnd;
                BoundingBox = { X = x; Y = y; Width = finalState.Width; Height = finalState.Height };
            }

            let wrappedWithClip = [clipStart] @ layoutWithDebug @ [clipEnd]

            channel.Reply wrappedWithClip

            {
                Tree = emptyTree
                OpenElements = []
                SequenceNumber = 0
                FontState = finalState.FontState
                PointerState = finalState.PointerState
                PreviousPointerState = finalState.PreviousPointerState
                PreviousLayout = layout
                DebugState = state.DebugState
                Width = state.Width
                Height = state.Height
            }

    let agent = MailboxProcessor.Start(fun inbox ->

        let rec messageLoop state = async {
            let! msg = inbox.Receive()

            let state' = updateElementContext inbox state msg

            return! messageLoop state'
        }

        initElementContext measureFont pointerState width height
        |> messageLoop 
    )

    member _.OpenElement elementConfig = 
        agent.Post <| OpenElement elementConfig
    
    member _.CloseElement () =
        agent.Post CloseElement
    
    member _.SetPointerState pointerState =
        agent.Post <| SetPointerState pointerState
    
    member _.TextElement textConfig text =
        agent.Post <| AddTextElement (textConfig, text)
    
    member _.ImageElement imageConfig =
        agent.Post <| AddImageElement imageConfig
    
    member _.DebugUpdate debugMessage =
        agent.Post <| DebugUpdate debugMessage
    
    member _.Open showDebug =
        agent.Post <| InitRoot showDebug
    
    member _.Close (x,y) =
        agent.PostAndReply ((fun channel -> GetElements ((x,y),channel)), -1)