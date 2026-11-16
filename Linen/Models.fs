namespace Linen

open System.Numerics
open Flax.ElementBuilder
open Flax.ElementContextModels
open Flax.ElementContext

module Models =

    type LinenItem =
        | Viewable of LinenViewable
        | InputListener of LinenListener
    and LinenViewable =
        | Element of Node
        | DebugElement of Node
        | CustomView of (unit -> unit)
    and LinenListener =
        {
            Listen: unit -> bool
            OnRespond: unit -> unit
        }

    type LinenLoopModel =
        {
            Viewables: LinenViewable list
            Listeners: LinenListener list
        }

    type LinenMessage
        = SetViewables of LinenViewable list
        | SetListeners of LinenListener list
        | GetViewables of AsyncReplyChannel<LinenViewable list>
        | GetListeners of AsyncReplyChannel<LinenListener list>
    
    type ScrollState =
        {
            WheelDelta: Vector2
            TimeDelta: float32
        }