namespace Linen

open Models

module LinenAgent =

    let splitItems linenItems =
        let viewables, listeners =
            linenItems
            |> List.fold (fun (v,l) vr ->
                match vr with
                | Viewable vi -> (vi::v, l)
                | InputListener il -> (v, il :: l)
            ) ([],[])
        (viewables, listeners)

    type LinenLoopState<'d, 'l> (data: 'd) =
        static let init custom =
            {
                Flax = {
                    FlaxNode = None;
                    IsDebug = false;
                    Coor = None
                }
                CustomData =custom
                Viewables = []
                Listeners = []
            }

        static let update state msg =
            match msg with
            | SetLinenView linenView ->
                let (viewables, listeners) = splitItems linenView.Items
                { state with
                    Flax = linenView.Flax
                    Viewables = viewables
                    Listeners = listeners
                }
            | SetCustomData data ->
                { state with CustomData = data }
            | GetDrawingInfo channel ->
                let info = 
                    {
                        Flax = state.Flax
                        CustomData = state.CustomData
                        Viewables = state.Viewables
                    }
                channel.Reply info
                state
            | GetListeners channel ->
                channel.Reply state.Listeners
                state

        let agent = MailboxProcessor.Start(fun inbox ->

            let rec messageLoop state = async {
                let! msg = inbox.Receive()

                let state' = update state msg

                return! messageLoop state'
            }

            init data
            |> messageLoop 
        )

        member _.SetLinenView (linenView: LinenView<'d, 'l>) = 
            agent.Post <| SetLinenView linenView

        member _.SetCustomData data = 
            agent.Post <| SetCustomData data

        member _.GetDrawingInfo () =
            agent.PostAndReply ((fun channel -> GetDrawingInfo channel), -1)

        member _.GetListeners () =
            agent.PostAndReply ((fun channel -> GetListeners channel), -1)