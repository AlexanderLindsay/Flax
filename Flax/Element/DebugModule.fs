module Flax.DebugModule

open Element
open ElementTreeModule
open ColorModule
open ElementContextModels
open Attributes.Models
open Attributes.Configs
open Attributes.Setup
open OpenElementFuncs

let initDebugState = 
    {
        ShowDebug = false;
        SelectedId = None;
        ElementStates = Map.empty;
        ShowMessages = true;
    }

let toggleElementExpandState elementId (elements: ElementStateMap) =
    elements
    |> Map.change elementId (fun ele ->
        ele
        |> Option.map (fun es -> 
            { es with IsExpanded = not es.IsExpanded }
        )
        |> Option.defaultValue { DebugElementId = elementId; IsExpanded = false }
        |> Some
    )

let updateDebugModel msg state =
    match msg with
    | SelectElement elementId ->
        { state with SelectedId = Some elementId; ShowMessages = false }
    | Deselect ->
        { state with SelectedId = None }
    | ToggleExpandElement elementId ->
        { state with ElementStates = toggleElementExpandState elementId state.ElementStates }
    | ShowMessages ->
        { state with ShowMessages = true }
    | SelectMessage elementId ->
        { state with SelectedId = Some elementId }
    

//**************************
//render debug model functions
//**************************

let renderDebugLabelBox color text state =
    let debugColors = state.Options.DebugColors
    let boxConfig =
        [
            attrs.backgroundColor color
            attrs.pad { All 2us }
            attrs.cornerRadius { All 2f }
        ]
        |> Attributes.Funcs.buildContainerConfig

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig

    state
    |> openContainerElement boxConfig
    |> addTextElement textConfig text
    |> closeOpenElement

let renderDebugExpandCollapseButton post elementId hasChildren debugElementStates state =
    let debugColors = state.Options.DebugColors
    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let toggleExpand = (fun _ (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then post (DebugUpdate <| ToggleExpandElement elementId) else ()
    )

    let expandCollapseButtonConfigBase =
        [
            attrs.pad { All 7us }
            attrs.size { Height (grow 0f 25f)}
            attrs.alignX CenterX
            attrs.alignY CenterY
        ]
    
    let expandCollapseButtonConfig =
        expandCollapseButtonConfigBase @ [
            attrs.border {
                Color debugColors.BorderColor
                All 1us
            }
            attrs.onHover toggleExpand
            attrs.hover [
                attrs.backgroundColor debugColors.HoverColor
            ]
        ]
        |> Attributes.Funcs.buildContainerConfig
    
    let squareConfig =
        [
            attrs.size { Width (fixedSize 5f); Height (fixedSize 5f)}
            attrs.backgroundColor debugColors.BorderColor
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

let addTextDetail rowLeftPadding rowColor element state =
    let debugColors = state.Options.DebugColors

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig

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
        state
        |> openContainerElement textContainerConfig
        |> addTextElement textConfig (sprintf "\"%s\"" textData.RawText)
        |> closeOpenElement
    | _ -> state

let addTypeLabels renderCommands state =
    let debugColors = state.Options.DebugColors

    renderCommands
    |> List.fold (fun st renderCommand ->
        match renderCommand.RenderType with
        | Rectangle rectData ->
            st
            |> renderDebugLabelBox debugColors.RectangleTypeColor "Rectangle"
        | Border borderData ->
            let hasBorders =
                borderData.Borders.BottomBorder > 0us
                || borderData.Borders.TopBorder > 0us
                || borderData.Borders.LeftBorder > 0us
                || borderData.Borders.RightBorder > 0us
            if hasBorders then
                st
                |> renderDebugLabelBox debugColors.BorderTypeColor "Border"
            else
                st
        | Text _ ->
            st
            |> renderDebugLabelBox debugColors.TextTypeColor "Text"
        | Image _ ->
            st
            |> renderDebugLabelBox debugColors.ImageTypeColor "Image"
        | _ ->
            st
    ) state

let elementToDebugRow (inbox: MailboxProcessor<ElementContextMessage>) state debugElementStates index depth hasChildren renderCommands (element: Element) =
    let debugColors = state.Options.DebugColors

    let rowLeftPadding = 5us + (uint16 depth * 15us)
    let rowColor = if index % 2 = 0 then debugColors.EvenRowColor else debugColors.OddRowColor
    let rowConfig = 
        [
            attrs.gap 10us
            attrs.pad { Left rowLeftPadding; Top 1us; Right 5us; Bottom 1us; }
            attrs.backgroundColor rowColor
            attrs.size {
                Width fillSpace
            }
            attrs.alignY CenterY
        ]
        |> Attributes.Funcs.buildContainerConfig

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let setSelected = (fun _ (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then inbox.Post (DebugUpdate <| SelectElement element.ElementId) else ()
    )
    
    let rowLabelConfig = 
        [
            attrs.size { Width (growo None None)}
            attrs.pad { All 5us }
            attrs.gap 15us
            attrs.onHover setSelected
            attrs.hover [
                attrs.backgroundColor debugColors.HoverColor
            ]
        ]
        |> Attributes.Funcs.buildContainerConfig
    
    let label =
        element.ElementId.Name
        |> Option.defaultValue (sprintf "%d" element.ElementId.SequenceNumber)
    
    state
    |> openContainerElement rowConfig
    |> renderDebugExpandCollapseButton inbox.Post element.ElementId hasChildren debugElementStates
    |> openContainerElement rowLabelConfig
    |> addTextElement textConfig label
    |> addTypeLabels renderCommands
    |> closeOpenElement
    |> closeOpenElement
    |> addTextDetail rowLeftPadding rowColor element

let createDebugElements inbox sourceTree (renderCommandsMap: Map<ElementId, RenderCommand list>) (debugState: ElementContextState) =

    let containerConfig =
        [
            attrs.size { 
                Width fillSpace; 
                Height (fixedSize <| float32 (debugState.Height - debugState.Options.DebugPropertiesHeight))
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
            let renderCommands, element = rep
            let s' =
                element
                |> elementToDebugRow inbox s debugElementStates i depth hasChildren renderCommands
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
    let debugColors = state.Options.DebugColors

    let containerConfig =
        [
            attrs.size { Width fillSpace }
            attrs.pad { All 5us }
            attrs.border { 
                Color debugColors.BorderColor
                Bottom 1us
            }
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
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig

    let subtitleConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.SubtitleColor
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
    let debugColors = state.Options.DebugColors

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
                txt.fontColor debugColors.TextColor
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

let addRenderCommandDetails renderCommands elementContextState =
    renderCommands
    |> List.fold (fun state renderCommand ->
        match renderCommand.RenderType with
        | Rectangle rectData ->
            state
            |> addDebugTitleRow "Rectangle" None
            |> addDebugDetailRow "Background Color" (Some <| sprintf "%A" rectData.BackgroundColor)
            |> addDebugDetailRow "Corner Radius" (Some <| sprintf "%A" rectData.CornerRadius)
        | Border borderData ->
            state
            |> addDebugTitleRow "Border" None
            |> addDebugDetailRow "Left" (Some <| sprintf "%A" borderData.Borders.LeftBorder)
            |> addDebugDetailRow "Top" (Some <| sprintf "%A" borderData.Borders.TopBorder)
            |> addDebugDetailRow "Right" (Some <| sprintf "%A" borderData.Borders.RightBorder)
            |> addDebugDetailRow "Bottom" (Some <| sprintf "%A" borderData.Borders.BottomBorder )
            |> addDebugDetailRow "Corner Radius" (Some <| sprintf "%A" borderData.CornerRadius)
        | Image imageData ->
            state
            |> addDebugTitleRow "Image" None
            |> addDebugDetailRow "Image Id" (Some <| sprintf "%A" imageData.ImageId)
            |> addDebugDetailRow "Image Tint" (Some <| sprintf "%A" imageData.ImageTint)
            |> addDebugDetailRow "Corner Radius" (Some <| sprintf "%A" imageData.CornerRadius)
        | Text textData ->
            state
            |> addDebugTitleRow "Text" None
            |> addDebugDetailRow "Font Id" (Some <| sprintf "%A" textData.FontId)
            |> addDebugDetailRow "Color" (Some <| sprintf "%A" textData.TextColor)
        | _ -> state
    ) elementContextState

let addMessages (inbox: MailboxProcessor<ElementContextMessage>) messages state = 
    let debugColors = state.Options.DebugColors

    let selectMessage id = (fun _ (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then inbox.Post (DebugUpdate <| SelectMessage id) else ()
    )

    let rowConfig id =
        let select = selectMessage id
        [
            attrs.size { Width fillSpace}
            attrs.pad { All 5us }
            attrs.gap 5us
            attrs.onHover select
            attrs.hover [
                attrs.backgroundColor debugColors.HoverColor
            ]
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let elementIdConfig =
        [
            attrs.alignX Left
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let messageTextConfig =
        [
        ]
        |> Attributes.Funcs.buildContainerConfig 

    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig
    
    messages
    |> List.fold (fun st msg ->
        let id, m = msg

        let elementIdText =
            sprintf "%s (%d)" (Option.defaultValue "" id.Name) id.SequenceNumber
        
        let messageText =
            match m with
            | WarningMessage w -> sprintf "Warning | %s" w
            | ErrorMessage e -> sprintf "Error   | %s" e

        st
        |> openContainerElement (rowConfig id)
        |> openContainerElement elementIdConfig
        |> addTextElement textConfig elementIdText
        |> closeOpenElement
        |> openContainerElement messageTextConfig
        |> addTextElement textConfig messageText
        |> closeOpenElement
        |> closeOpenElement
    ) state

let addDebugDetailSection inbox renderCommandsMap tree state =
    let debugColors = state.Options.DebugColors

    let sectionConfig =
        [
            attrs.id "debug details"
            attrs.size { 
                Width fillSpace
                Height (fixedSize <| float32 state.Options.DebugPropertiesHeight)
            }
            attrs.clipVertical
            attrs.backgroundColor debugColors.BackgroundColor
            attrs.direction TopToBottom
            attrs.border { 
                Color debugColors.BorderColor
                Top 1us
            }
            attrs.pad { Bottom 20us }
        ]
        |> Attributes.Funcs.buildContainerConfig 

    match state.DebugState.ShowMessages with
    | true ->
        state
        |> openContainerElement sectionConfig
        |> addDebugTitleRow "Messages" None
        |> addMessages inbox state.Messages
        |> closeOpenElement
    | false ->
        state.DebugState.SelectedId
        |> Option.map (fun selectedId ->
            let name = 
                selectedId.Name

            let num =
                sprintf "%d" selectedId.SequenceNumber
                |> Some

            let renderCommands =
                renderCommandsMap
                |> Map.tryFind selectedId
                |> Option.defaultValue []

            let boundingBox = 
                renderCommands
                |> List.tryHead
                |> Option.map (fun rc ->
                    sprintf "%A" rc.BoundingBox
                )
            let element =
                getElement tree selectedId

            let layout =
                element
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
            |> addRenderCommandDetails renderCommands
            |> closeOpenElement
        )
        |> Option.defaultValue
            state
            |> openContainerElement sectionConfig
            |> addDebugTitleRow "Layout Config" None
            |> closeOpenElement

let addShowMessagesRow (inbox: MailboxProcessor<ElementContextMessage>) messagesCount state =
    let debugColors = state.Options.DebugColors

    let showMessages = (fun _ (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then inbox.Post (DebugUpdate ShowMessages) else ()
    )

    let rowConfig =
        [
            attrs.size { Width fillSpace}
            attrs.pad { All 5us }
            attrs.gap 5us
            attrs.onHover showMessages
            attrs.border { 
                Color debugColors.BorderColor
                Bottom 1us
            }
            attrs.hover [
                attrs.backgroundColor debugColors.HoverColor
            ]
        ]
        |> Attributes.Funcs.buildContainerConfig 
    
    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor debugColors.TextColor
        ]
        |> Attributes.Funcs.buildTextConfig
    
    let rowText =
        match messagesCount with
        | mc when mc <= 0 -> "No Warnings or Errors"
        | 1 -> "1 Warning or Error"
        | x -> sprintf "%d Warnings or Errors" x

    state
    |> openContainerElement rowConfig
    |> addTextElement textConfig rowText
    |> closeOpenElement

let createDebugSidebar inbox finalize (state: ElementContextState) (renderCommands: RenderCommand list) =
    let debugColors = state.Options.DebugColors

    match state.DebugState.ShowDebug with
    | true ->
        let renderCommandsMap =
            renderCommands
            |> List.map (fun rc -> rc.Id, rc)
            |> List.fold (fun m p ->
                let id, rc = p
                m
                |> Map.change id (fun vl ->
                    match vl with
                    | None -> Some [rc]
                    | Some lst -> Some (rc :: lst)
                )
            ) Map.empty
        
        let selectedRenderCommands =
            state.DebugState.SelectedId
            |> Option.bind (fun id ->
                renderCommandsMap
                |> Map.tryFind id
                |> Option.defaultValue []
                |> List.filter (fun rc ->
                    match rc.RenderType with
                    | Rectangle _ -> true
                    | Text _ -> true
                    | Image _ -> true
                    | CustomDisplay _ -> true
                    | _ -> false
                )
                |> List.tryHead
            )
            |> Option.map (fun rc ->
                let debugBorderInnerWidth = 1us
                let debugBorderOuterWidth = 3us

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
                                BorderColor = debugColors.SelectedDebugOuterColor
                                LeftBorder = debugBorderOuterWidth
                                RightBorder = debugBorderOuterWidth
                                TopBorder = debugBorderOuterWidth
                                BottomBorder = debugBorderOuterWidth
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
                                BorderColor = debugColors.SelectedDebugInnerColor
                                LeftBorder = debugBorderInnerWidth
                                RightBorder = debugBorderInnerWidth
                                TopBorder = debugBorderInnerWidth
                                BottomBorder = debugBorderInnerWidth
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
                    Width (fixedSize <| float32 state.Options.DebugWidth)
                    Height (fixedSize <| float32 state.Height)
                }
                attrs.direction TopToBottom
                attrs.backgroundColor debugColors.BackgroundColor
            ]
            |> Attributes.Funcs.buildContainerConfig 

        let sidebar = 
            Element.element sidebarConfig debugSidebarId
        
        let messageCount =
            state.Messages
            |> List.length

        let debugState = 
            { state with
                SequenceNumber = state.SequenceNumber + 1;
                Tree = createTree sidebar;
                OpenElements = [sidebar];
            }
            |> addDebugTitleRow "Debug Tools" None
            |> addShowMessagesRow inbox messageCount
            |> createDebugElements inbox state.Tree renderCommandsMap
            |> addDebugDetailSection inbox renderCommandsMap state.Tree
            |> closeOpenElements
            |> finalize
        
        let debugTree = debugState.Tree
        
        let stateWithScrollOffsets =
            { state with 
                ScrollOffsets = debugState.ScrollOffsets
            }
        
        stateWithScrollOffsets, Some debugTree, selectedRenderCommands

    | false ->
        state, None, None