module Flax.DebugModule

open Element
open ElementTreeModule
open ColorModule
open ElementContextModels
open Attributes.Models
open Attributes.Configs
open Attributes.Setup
open OpenElementFuncs

let DEBUG_WIDTH = 400
let DEBUG_PROPERTIES_HEIGHT = 300

module DebugColors = 
    let backgroundColor = Colors.Custom 68 17 81 255
    let hoverColor = Colors.Custom 125 125 125 255
    let evenRowColor = Colors.Custom 20 20 20 255
    let oddRowColor = Colors.Custom 75 75 75 255
    let borderColor = Colors.Custom 200 200 200 255
    let textColor = Colors.Custom 200 200 200 255
    let subtitleColor = Colors.Custom 150 150 150 255
    let selectedDebugInnerColor = Colors.Custom 200 25 25 255
    let selectedDebugOuterColor = Colors.Custom 200 200 200 255
    let rectangeTypeColor = Colors.Custom 240 140 40 255 
    let borderTypeColor = Colors.Custom 40 140 240 255 
    let textTypeColor = Colors.Custom 240 40 240 255 
    let imageTypeColor = Colors.Custom 80 245 40 255 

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
            txt.fontColor DebugColors.textColor
        ]
        |> Attributes.Funcs.buildTextConfig

    state
    |> openContainerElement boxConfig
    |> addTextElement textConfig text
    |> closeOpenElement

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
            attrs.hover [
                attrs.backgroundColor DebugColors.hoverColor
            ]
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

let addTextDetail rowLeftPadding rowColor element state =
    
    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.textColor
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
    renderCommands
    |> List.fold (fun st renderCommand ->
        match renderCommand.RenderType with
        | Rectangle rectData ->
            st
            |> renderDebugLabelBox DebugColors.rectangeTypeColor "Rectangle"
        | Border borderData ->
            let hasBorders =
                borderData.Borders.BottomBorder.BorderWidth > 0us
                || borderData.Borders.TopBorder.BorderWidth > 0us
                || borderData.Borders.LeftBorder.BorderWidth > 0us
                || borderData.Borders.RightBorder.BorderWidth > 0us
            if hasBorders then
                st
                |> renderDebugLabelBox DebugColors.borderTypeColor "Border"
            else
                st
        | Text _ ->
            st
            |> renderDebugLabelBox DebugColors.textTypeColor "Text"
        | Image _ ->
            st
            |> renderDebugLabelBox DebugColors.imageTypeColor "Image"
        | _ ->
            st
    ) state

let elementToDebugRow (inbox: MailboxProcessor<ElementContextMessage>) state debugElementStates index depth hasChildren renderCommands (element: Element) =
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
            attrs.gap 15us
            attrs.onHover setSelected
            attrs.hover [
                attrs.backgroundColor DebugColors.hoverColor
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
                Height (fixedSize <| float32 (debugState.Height - DEBUG_PROPERTIES_HEIGHT))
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
    let selectMessage id = (fun (pointerState: PointerState) -> 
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
                attrs.backgroundColor DebugColors.hoverColor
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
            txt.fontColor DebugColors.textColor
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
    let sectionConfig =
        [
            attrs.id "debug details"
            attrs.size { 
                Width fillSpace
                Height (fixedSize <| float32 DEBUG_PROPERTIES_HEIGHT)
            }
            attrs.clipVertical
            attrs.backgroundColor DebugColors.backgroundColor
            attrs.direction TopToBottom
            attrs.border { Top (1us, DebugColors.borderColor) }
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
    let showMessages = (fun (pointerState: PointerState) -> 
        if pointerState.LeftButtonState.IsPressedThisFrame then inbox.Post (DebugUpdate ShowMessages) else ()
    )

    let rowConfig =
        [
            attrs.size { Width fillSpace}
            attrs.pad { All 5us }
            attrs.gap 5us
            attrs.onHover showMessages
            attrs.border { Bottom (1us, DebugColors.borderColor) }
            attrs.hover [
                attrs.backgroundColor DebugColors.hoverColor
            ]
        ]
        |> Attributes.Funcs.buildContainerConfig 
    
    let textConfig =
        [
            txt.fontId "default"
            txt.fontColor DebugColors.textColor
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
                let debugBorderInner = {
                    BorderColor = DebugColors.selectedDebugInnerColor
                    BorderWidth = 1us
                }
                let debugBorderOuter = {
                    BorderColor = DebugColors.selectedDebugOuterColor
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
                    Width (fixedSize <| float32 DEBUG_WIDTH)
                    Height (fixedSize <| float32 state.Height)
                }
                attrs.direction TopToBottom
                attrs.backgroundColor DebugColors.backgroundColor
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