module Flax.ElementContext

open Element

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
    = OpenElement
    | CloseElement
    | AddProperty
    | CloseContext of AsyncReplyChannel<Element list>

let finalize element =
    // to layout calculations here
    element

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
        let parentId,index =
            parent
            |> Option.map (fun p ->
                p.Id, p.Children.Length
            )
            |> Option.defaultValue (0,0)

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
        | OpenElement ->
            let parentId = 
                peek state.OpenElements
                |> Option.map (fun e -> e.Id)
                |> Option.defaultValue 0
            let element =
                {
                    SequenceNumber = state.SequenceNumber
                    Id = buildElementId parentId state.SequenceNumber 0;
                    Children = []
                }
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

    member _.OpenElement () = 
        agent.Post <| OpenElement
    
    member _.CloseElement () =
        agent.Post CloseElement
    
    member _.AddProperty () =
        agent.Post AddProperty
    
    member _.Close () =
        agent.PostAndReply ((fun channel -> CloseContext channel), 10)