namespace Linen

open Models
open Flax.ElementBuilder

module LinenAgent =

    type LinenLoopState () =
        static let init () =
            {
                Viewables = []
                Listeners = []
            }

        static let update state msg =
            match msg with
            | SetViewables viewables -> 
                { state with Viewables = viewables }
            | SetListeners listeners ->
                { state with Listeners = listeners }
            | GetViewables channel ->
                channel.Reply state.Viewables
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

            init ()
            |> messageLoop 
        )

        member _.SetViewables viewables = 
            agent.Post <| SetViewables viewables

        member _.SetListeners listeners = 
            agent.Post <| SetListeners listeners
        
        member _.GetViewables () =
            agent.PostAndReply ((fun channel -> GetViewables channel), -1)

        member _.GetListeners () =
            agent.PostAndReply ((fun channel -> GetListeners channel), -1)