module Flax.ElementContext

open Element
open Attributes
open FontMeasurement

type ElementContextState = {
    SequenceNumber: int;
    Elements: Element list;
    OpenElements: Element list;
    FontState: FontState;
}

let pop =
    function
    | i :: l -> Some i, l
    | [] -> None, []

let peek =
    function
    | i :: _ -> Some i
    | [] -> None

type ElementContextMessage
    = OpenElement of ElementConfig
    | CloseElement
    | AddTextElement of TextElementConfig * string
    | CloseContext of AsyncReplyChannel<Element list>

let toDimensions (elements: Element list) =
    elements
    |> List.fold (fun (widths, heights) element ->
        element.Width :: widths, element.Height :: heights
    ) ([0f],[0f])

let clampSize axis size =
    match axis with
    | Fit (minValue,maxValue) ->
        min (max size minValue) maxValue
    | Grow (minValue, maxValue) ->
        min (max size minValue) maxValue
    | Fixed value -> value
    | Percent _ ->
        0f

let setWidth width element =
    let limit =
        match element.ElementType with
        | Container container ->
            let axis = container.Config.Layout.Sizing.Width
            clampSize axis
        | _ -> id
    let width' =
        width
        |> limit
    { element with Width = width' }

let setHeight height element =
    let limit =
        match element.ElementType with
        | Container container ->
            let axis = container.Config.Layout.Sizing.Height
            clampSize axis
        | _ -> id
    let height' =
        height
        |> limit
    { element with Height = height' }

let sortChildren element =
    match element.ElementType with
    | Container container ->
        let container' = { container with Children = container.Children |> List.sortBy (fun e -> e.SequenceNumber)}
        { element with ElementType = Container container' }
    | _ -> element

let addChild element child =
    match element.ElementType with
    | Container container ->
        let container' = { container with Children = child :: container.Children }
        { element with ElementType = Container container' }
    | _ -> element

let buildGap gap elements = 
    let l = 
        elements
        |> List.length
    l * int gap
    |> float32

let noGap _ =
    0f

//steps for finalization
//* fit sizing widths
//* grow & shrink widths
//* wrap text
//* fit sizing heights
//* grow & shrink heights
//* positions
//* draw commands

let finalize element =
    match element.ElementType with
    | TextElement _ -> element
    | Container container ->
        let layout = container.Config.Layout
        let widths,heights = toDimensions container.Children
        let widthOp, heightOp, widthGapOp, heightGapOp = 
            match layout.Direction with
            | LeftToRight ->
                List.sum, List.max, buildGap layout.Gap, noGap
            | TopToBottom ->
                List.max, List.sum, noGap, buildGap layout.Gap
        
        let padding = layout.Padding
        let width = widthOp widths + float32 padding.Left + float32 padding.Right + widthGapOp container.Children
        let height = heightOp heights + float32 padding.Top + float32 padding.Bottom + heightGapOp container.Children

        element
        |> setWidth width
        |> setHeight height
        |> sortChildren

type ElementContext (measureFont) =

    static let initElementContext measureFont =
        {
            Elements = []
            OpenElements = []
            SequenceNumber = 0
            FontState = initFontState measureFont
        }
    
    static let closeTopOpenElement state =
        let toClose, withoutToClose = pop state.OpenElements
        let parent, withoutParent = pop withoutToClose

        let finalized =
            toClose
            |> Option.map finalize

        let openElements', elements' = 
            match finalized, parent with
            | Some f, Some p ->
                let p' = addChild p f
                p' :: withoutParent, state.Elements
            | Some f, None ->
                [], f :: state.Elements
            | None, Some p ->
                p :: withoutParent, state.Elements
            | None, None ->
                withoutParent, state.Elements

        { state with
            Elements = elements'
            OpenElements = openElements'
        }
    
    static let constructElementId state configId =
        let id =
            match configId with
            | Some idString -> buildId idString
            | None ->
                let (parentId, index) = 
                    peek state.OpenElements
                    |> Option.bind (fun e ->
                        match e.ElementType with
                        | Container container -> Some (e.Id, container)
                        | _ -> None
                    )
                    |> Option.map (fun (eId, e) -> 
                        eId, e.Children.Length)
                    |> Option.defaultValue (0,0)
                buildChildId parentId index
        id

    static let updateElementContext state msg =
        match msg with
        | OpenElement elementConfig ->
            let id = constructElementId state elementConfig.Id

            let element = Element.element elementConfig state.SequenceNumber id

            { state with
                OpenElements = element :: state.OpenElements
                SequenceNumber = state.SequenceNumber + 1
            }
        | CloseElement ->
            closeTopOpenElement state
        | AddTextElement (config: TextElementConfig, text) ->
            let id = constructElementId state config.Id
            let txt = Element.text config state.SequenceNumber text id
            let (container, remaining) = pop state.OpenElements
            match container with
            | Some c ->
                let container' =
                    addChild c txt
                { state with
                    OpenElements = container' :: remaining
                    SequenceNumber = state.SequenceNumber + 1
                }
            | _ -> state
        | CloseContext channel ->
            // close any unclosed elements (and the root which wouldn't have been closed)
            let mutable finalState = state
            while finalState.OpenElements.Length > 0 do
                finalState <- closeTopOpenElement finalState

            finalState.Elements
            |> List.sortBy (fun e -> e.SequenceNumber)
            |> channel.Reply
            state

    let agent = MailboxProcessor.Start(fun inbox ->

        let rec messageLoop state = async {
            let! msg = inbox.Receive()

            let state' = updateElementContext state msg

            return! messageLoop state'
        }

        initElementContext measureFont
        |> messageLoop 
    )

    member _.OpenElement elementConfig = 
        agent.Post <| OpenElement elementConfig
    
    member _.CloseElement () =
        agent.Post CloseElement
    
    member _.TextElement textConfig text =
        agent.Post <| AddTextElement (textConfig, text)
    
    member _.Close () =
        agent.PostAndReply ((fun channel -> CloseContext channel), 10)