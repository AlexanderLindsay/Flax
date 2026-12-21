module Flax.ElementContext

open Element
open FontMeasurement
open ElementTreeModule
open RenderCommands
open Helpers
open Attributes.Models
open Attributes.Configs
open DebugModule
open ElementContextModels
open OpenElementFuncs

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
                    match textElement.WrapMode with
                    | NoWrap ->
                        fs, currentTree
                    | Words ->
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
                        //exclude floating elements
                        |> Seq.choose (fun e ->
                            match e.ElementType with
                            | Container config ->
                                if config.Floating.IsNone then Some e else None
                            | _ -> Some e
                        )
                        |> Seq.map (fun childElement ->
                            float32 layout.Padding.Top + childElement.Dimensions.Height + float32 layout.Padding.Bottom
                        )
                        |> (fun s ->
                            if Seq.isEmpty s then Seq.ofList [0f] else s
                        )
                        |> Seq.max
                    let contentHeight = max maxChildHeight element.Dimensions.Height
                    currentTree
                    |> updateElement elementId (fun t e ->
                        { e with Dimensions.Height = clamp minHeight maxHeight contentHeight }
                    )
                | TopToBottom ->
                    let children = 
                        getChildElementIds elementId tree
                    let childHeights = 
                        children
                        |> Seq.choose (fun childId ->
                            getElement currentTree childId
                        )
                        //exclude floating elements
                        |> Seq.choose (fun e ->
                            match e.ElementType with
                            | Container config ->
                                if config.Floating.IsNone then Some e else None
                            | _ -> Some e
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

let clampScrollOffset eso =
    //slippage is extra space on the edges of the scroll
    let slippage = 60f

    let widthDiff =
        if eso.ClipHorizontal then (eso.ContentDimensions.Width + slippage) - eso.ScrollContainerDimensions.Width else 0f
    let heightDiff =
        if eso.ClipVertical then (eso.ContentDimensions.Height + slippage) - eso.ScrollContainerDimensions.Height else 0f
    
    let maxWidthOffset = max 0f widthDiff
    let maxHeightOffset = max 0f heightDiff

    let xOffset = clamp 0f maxWidthOffset eso.Offset.X
    let yOffset = clamp 0f maxHeightOffset eso.Offset.Y

    { eso with 
        Offset = vec xOffset yOffset
    }

let updateScrollData state =
    let updatedOffsets =
        state.ScrollOffsets
        |> Map.toList
        |> List.map (fun (id, eso) ->
            getElement state.Tree id
            |> Option.map (fun element ->
                let layout = getLayout element

                let leftRightPadding = 
                    layout.Padding.Left + layout.Padding.Right
                    |> float32
                let topBottomPadding = 
                    layout.Padding.Top + layout.Padding.Bottom
                    |> float32

                let children =
                    getChildElementIds id state.Tree
                    // filter out floating elements from child element list
                    // because they should not affect the scrolling of a parent container
                    |> Seq.choose (fun cid ->
                        let cem = getElement state.Tree cid
                        cem
                        |> Option.bind (fun child ->
                            match child.ElementType with
                            | Container config ->
                                if config.Floating.IsNone then Some child else None
                            | _ -> Some child
                        )
                    )

                let gapSize =
                    children
                    |> Seq.length
                    |> max 0
                    |> fun c -> float32 c * float32 layout.Gap
                
                let zeroDim = {
                    Width = 0f;
                    MinWidth = 0f;
                    Height = 0f;
                    MinHeight = 0f;
                }

                let innerDim = 
                    match layout.Direction with
                    | LeftToRight ->
                        let contentDim = 
                            children
                            |> Seq.fold (fun dim child ->
                                { dim with
                                    Width = dim.Width + child.Dimensions.Width;
                                    MinWidth = dim.Width + child.Dimensions.Width;
                                    Height = max dim.Height child.Dimensions.Height;
                                    MinHeight = max dim.Height child.Dimensions.Height;
                                }
                            ) { zeroDim with Width = gapSize; MinWidth = gapSize }
                        contentDim 
                    | TopToBottom ->
                        let contentDim = 
                            children
                            |> Seq.fold (fun dim child ->
                                { dim with
                                    Width = max dim.Width child.Dimensions.Width;
                                    MinWidth = max dim.Width child.Dimensions.Width;
                                    Height = dim.Height + child.Dimensions.Height;
                                    MinHeight = dim.Height + child.Dimensions.Height;
                                }
                            ) { zeroDim with Height = gapSize; MinHeight = gapSize }
                        contentDim 
                    |> (fun d ->
                        {
                            Width = d.Width + leftRightPadding
                            MinWidth = d.MinWidth + leftRightPadding
                            Height = d.Height + topBottomPadding
                            MinHeight = d.MinHeight + topBottomPadding
                        }
                    )
                
                let scrollData =
                    { eso with
                        ScrollContainerDimensions = element.Dimensions;
                        ContentDimensions =
                            {
                                Width = if eso.ClipHorizontal then innerDim.Width else element.Dimensions.Width;
                                MinWidth = if eso.ClipHorizontal then innerDim.MinWidth else element.Dimensions.MinWidth;
                                Height = if eso.ClipVertical then innerDim.Height else element.Dimensions.Height;
                                MinHeight = if eso.ClipVertical then innerDim.MinHeight else element.Dimensions.MinHeight;
                            }
                    }
                    |> clampScrollOffset
                id, scrollData
            )
            |> Option.defaultValue (id, eso)
        )
        |> Map.ofList
    { state with ScrollOffsets = updatedOffsets }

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
    |> updateScrollData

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

let handleMouseState (pointerState: PointerState) (previousPointerState: PointerState) tree layout =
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
    |> List.mapi (fun index rc ->
        (index, rc)
    )
    |> List.choose (fun (index, rc) ->
        let isHovered = checkInBox rc.BoundingBox pointerState.Position
        let wasHovered = checkInBox rc.BoundingBox previousPointerState.Position

        let result = index, isHovered, wasHovered, rc
        match isHovered, wasHovered with
        | true, _ -> Some result
        | false, true -> Some result
        | _ -> None
    )
    |> List.choose (fun (index, isHovered, wasHovered, rc) ->
        getElement tree rc.Id
        |> Option.bind (fun element ->
            match element.ElementType with
            | Container containerConfig ->
                (index, isHovered, wasHovered, rc.BoundingBox, element, containerConfig)
                |> Some
            | _ -> None
        )
    )
    |> List.sortByDescending (fun (index, _, _, boundingBox, element, containerConfig) ->
        let zIndex = 
            containerConfig.Floating
            |> Option.map (fun f -> f.ZIndex)
            |> Option.defaultValue 0s
        (zIndex, index)
    )
    |> List.fold (fun (handle, clickCaptureMap) (_, isHovered, wasHovered, boundingBox, element, containerConfig) ->

        match handle with
        | false -> (handle, clickCaptureMap)
        | true ->
            if wasHovered && not isHovered then
                containerConfig.OnExit
                |> Option.iter (fun a -> a boundingBox pointerState)

            match isHovered with
            | false -> (handle, clickCaptureMap)
            | true ->
                containerConfig.OnHover
                |> Option.iter (fun a -> a boundingBox pointerState)

                let clickCaptureMap' =
                    containerConfig.OnClick
                    |> List.fold (fun captureMap (button, clickType, action) ->
                        let alreadyHandled = 
                            clickCaptureMap
                            |> Map.containsKey (button, clickType)
                        match alreadyHandled with
                        | true -> captureMap
                        | false ->
                            let buttonState = getButtonState pointerState button
                            match clickType,buttonState with
                            | Held,Pressed ->
                                action boundingBox pointerState
                                |> function
                                | Passthrough -> captureMap
                                | Capture ->
                                    captureMap
                                    |> Map.add (button, clickType) true
                            | Clicked,PressedThisFrame ->
                                action boundingBox pointerState
                                |> function
                                | Passthrough -> captureMap
                                | Capture ->
                                    captureMap
                                    |> Map.add (button, clickType) true
                            | JustReleased,ReleasedThisFrame ->
                                action boundingBox pointerState
                                |> function
                                | Passthrough -> captureMap
                                | Capture ->
                                    captureMap
                                    |> Map.add (button, clickType) true
                            | _ -> captureMap
                    ) clickCaptureMap

                let handle' =
                    containerConfig.Floating
                    |> Option.map (fun floatingConfig ->
                        match floatingConfig.CaptureMode with
                        | Passthrough -> true
                        | Capture -> false
                    )
                    |> Option.defaultValue true
                handle', clickCaptureMap'
    ) (true, Map.empty)
    |> ignore 

let updateMouseScrollStates mouseScroll state =

    let mouseScrollRatio = 10f

    //get hovered scrolls
    //find "highest" scroll container
    //update "highest" scroll container with delta

    let highestScrollElementId =
        state.ScrollOffsets
        |> Map.toList
        |> List.where (fun (id, _) ->
            checkIfHover state id
        )
        |> List.sortByDescending (fun (id,_) ->
            getDepth state.Tree id
        )
        |> List.tryHead
        |> Option.map fst

    let scrollOffsets =
        match highestScrollElementId with
        | Some elementId ->
            state.ScrollOffsets
            |> Map.change elementId (fun eso ->
                eso
                |> Option.map (fun scrollData ->
                    //convert y position to a positive offset to make clamping it easier
                    { scrollData with
                        Offset = vec (mouseScroll.Delta.X * mouseScrollRatio + scrollData.Offset.X) (mouseScroll.Delta.Y * mouseScrollRatio * -1f + scrollData.Offset.Y)
                    }
                    |> clampScrollOffset
                )
            )
        | None -> state.ScrollOffsets
        
    { state with ScrollOffsets = scrollOffsets }

let setScrollOffset elementId offset state =
    let scrollOffsets =
        state.ScrollOffsets
        |> Map.change elementId (fun eso ->
            eso
            |> Option.map (fun data ->
                { data with Offset = offset }
            )
        )

    { state with ScrollOffsets = scrollOffsets }

let updateButtonState current previous =
    match current, previous with
    | CurrentlyReleased, ReleasedThisFrame -> Released
    | CurrentlyReleased, Released -> Released
    | CurrentlyReleased, Pressed -> ReleasedThisFrame
    | CurrentlyReleased, PressedThisFrame -> ReleasedThisFrame
    | CurrentlyPressed, PressedThisFrame -> Pressed
    | CurrentlyPressed, Pressed -> Pressed
    | CurrentlyPressed, Released -> PressedThisFrame
    | CurrentlyPressed, ReleasedThisFrame -> PressedThisFrame

let updatePointerState immediate (previous: PointerState) =
    { previous with
        Position = immediate.Position
        LeftButtonState = updateButtonState immediate.LeftButtonState previous.LeftButtonState
        RightButtonState = updateButtonState immediate.RightButtonState previous.RightButtonState
    }

type ElementContext (measureFont, pointerState, width, height, options) =

    static let initElementContext measureFont pointerState width height options=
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
            ScrollOffsets = Map.empty
            Messages = []
            Options = options
        }

    static let updateElementContext inbox state msg =
        match msg with
        | InitRoot showDebug ->
            let width = if showDebug then state.Width - state.Options.DebugWidth else state.Width
            let root = createRoot (float32 width) (float32 state.Height)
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
        | SetDimensions (width,height) ->
            { state with Width = width; Height = height }
        | SetPointerState ps ->
            { state with PointerState = ps; PreviousPointerState = state.PointerState }
        | UpdatePointerState ips ->
            let currentPointerState = updatePointerState ips state.PointerState
            { state with PointerState = currentPointerState; PreviousPointerState = state.PointerState }
        | GetPointerState channel ->
            channel.Reply state.PointerState
            state
        | GetHoveredElements channel ->
            let hoveredElements =
                state.PreviousLayout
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
                |> List.where (fun rc ->
                    checkInBox rc.BoundingBox state.PointerState.Position
                )
                |> List.map (fun rc -> rc.Id)

            channel.Reply hoveredElements

            state
        | UpdateMouseScroll sd ->
            state
            |> updateMouseScrollStates sd
        | SetScrollOffset (elementId, offset) ->
            state
            |> setScrollOffset elementId offset
        | GetScrollData (elementId,channel) ->
            state.ScrollOffsets
            |> Map.tryFind elementId
            |> channel.Reply

            state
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
                |> buildRenderCommands (x,y) finalizedState.ScrollOffsets
            
            handleMouseState finalizedState.PointerState finalizedState.PreviousPointerState finalizedState.Tree layout

            let (finalState, debugSidebar, selectedBorder) = createDebugSidebar inbox finalize finalizedState layout
            let debugLayoutCommands = 
                debugSidebar
                |> Option.map (buildRenderCommands (x + float32 (finalState.Width - finalState.Options.DebugWidth),y) finalState.ScrollOffsets)
                |> Option.defaultValue []

            debugSidebar
            |> Option.iter (fun debugTree -> 
                handleMouseState finalState.PointerState finalState.PreviousPointerState debugTree debugLayoutCommands
            )
            
            let layoutWithDebug = 
                layout @ (Option.defaultValue [] selectedBorder)
                |> List.append 
                <| debugLayoutCommands
            
            let clipStart = {
                Id = { Name = Some "root_clip_start"; SequenceNumber = 0 };
                RenderType = ScissorStart;
                BoundingBox = buildBox x y (float32 finalState.Width) (float32 finalState.Height) 
            }

            let clipEnd = {
                Id = { Name = Some "root_clip_end"; SequenceNumber = 0 };
                RenderType = ScissorEnd;
                BoundingBox = buildBox x y (float32 finalState.Width) (float32 finalState.Height) 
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
                PreviousLayout = wrappedWithClip
                DebugState = state.DebugState
                Width = state.Width
                Height = state.Height
                ScrollOffsets = finalState.ScrollOffsets
                Messages = []
                Options = finalState.Options
            }

    let agent = MailboxProcessor.Start(fun inbox ->

        let rec messageLoop state = async {
            let! msg = inbox.Receive()

            let state' = updateElementContext inbox state msg

            return! messageLoop state'
        }

        initElementContext measureFont pointerState width height options
        |> messageLoop 
    )

    member _.OpenElement elementConfig = 
        agent.Post <| OpenElement elementConfig
    
    member _.CloseElement () =
        agent.Post CloseElement
    
    member _.SetDimensions width height =
        agent.Post <| SetDimensions (width, height)
    
    member _.SetPointerState pointerState =
        agent.Post <| SetPointerState pointerState

    member _.UpdatePointerState pointerState =
        agent.Post <| UpdatePointerState pointerState
    
    member _.GetHoveredElements () =
        agent.PostAndReply ((fun channel -> GetHoveredElements channel), -1)

    member _.GetPointerState () =
        agent.PostAndReply ((fun channel -> GetPointerState channel), -1)

    member _.UpdateMouseScroll (delta: System.Numerics.Vector2) deltaTime =
        if delta.X <> 0f || delta.Y <> 0f then
            agent.Post <| UpdateMouseScroll { Delta = delta; DeltaTime = deltaTime }
    
    member _.UpdateScrollData elementId offset =
        agent.Post <| SetScrollOffset (elementId, offset)
    
    member _.GetScrollData elementId =
        agent.PostAndReply ((fun channel -> GetScrollData (elementId,channel)), -1)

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

let elementContext width height measureFont initialPointerState =
    ElementContext (measureFont, initialPointerState, width, height, Flax.Models.defaultFlaxOptions)

let elementContextWithOptions width height measureFont initialPointerState options =
    ElementContext (measureFont, initialPointerState, width, height, options)