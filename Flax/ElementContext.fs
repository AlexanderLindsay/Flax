module Flax.ElementContext

open Element
open Attributes

type ElementContextState = {
    SequenceNumber: int;
    Elements: Element list;
    OpenElements: Element list;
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
    | AddProperty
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
    let width' =
        width
        |> clampSize element.Config.Layout.Sizing.Width
    { element with Width = width' }

let setHeight height element =
    let height' =
        height
        |> clampSize element.Config.Layout.Sizing.Height
    { element with Height = height' }

let sortChildren element =
    { element with Children = element.Children |> List.sortBy (fun e -> e.SequenceNumber)}

let buildGap gap elements = 
    let l = 
        elements
        |> List.length
    l * int gap
    |> float32

let noGap _ =
    0f

let finalize element =
    let layout = element.Config.Layout
    let widths,heights = toDimensions element.Children
    let widthOp, heightOp, widthGapOp, heightGapOp = 
        match layout.Direction with
        | LeftToRight ->
            List.sum, List.max, buildGap layout.Gap, noGap
        | TopToBottom ->
            List.max, List.sum, noGap, buildGap layout.Gap
    
    let padding = layout.Padding
    let width = widthOp widths + float32 padding.Left + float32 padding.Right + widthGapOp element.Children
    let height = heightOp heights + float32 padding.Top + float32 padding.Bottom + heightGapOp element.Children

    element
    |> setWidth width
    |> setHeight height
    |> sortChildren

type ElementContext () =

    static let initElementContext () =
        {
            Elements = []
            OpenElements = []
            SequenceNumber = 0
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
                let p = { p with Children = f :: p.Children }
                p :: withoutParent, state.Elements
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

    static let updateElementContext state msg =
        match msg with
        | OpenElement elementConfig ->

            let id =
                match elementConfig.Id with
                | Some idString -> buildId idString
                | None ->
                    let (parentId, index) = 
                        peek state.OpenElements
                        |> Option.map (fun e -> e.Id, e.Children.Length)
                        |> Option.defaultValue (0,0)
                    buildChildId parentId index

            let element = Element.element elementConfig state.SequenceNumber id

            { state with
                OpenElements = element :: state.OpenElements
                SequenceNumber = state.SequenceNumber + 1
            }
        | CloseElement ->
            closeTopOpenElement state
        | AddProperty ->
            state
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

        initElementContext ()
        |> messageLoop 
    )

    member _.OpenElement elementConfig = 
        agent.Post <| OpenElement elementConfig
    
    member _.CloseElement () =
        agent.Post CloseElement
    
    member _.AddProperty () =
        agent.Post AddProperty
    
    member _.Close () =
        agent.PostAndReply ((fun channel -> CloseContext channel), 10)