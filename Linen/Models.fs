namespace Linen

open System.Numerics
open Flax.ElementBuilder

module Models =

    type LinenItem<'d> =
        | Viewable of LinenViewable<'d>
        | InputListener of LinenListener
    and LinenViewable<'d> =
        | DrawBefore of ('d -> unit)
        | DrawAfter of ('d -> unit)
    and LinenListener =
        {
            Listen: unit -> bool
            OnRespond: unit -> unit
        }
    
    type FlaxViewInfo =
        {
            FlaxNode: Node option;
            IsDebug: bool;
            Coor: Vector2 option;
        }
    
    type LinenView<'d> =
        {
            Flax: FlaxViewInfo
            Items: LinenItem<'d> list
        }

    type LinenLoopModel<'d> =
        {
            Flax: FlaxViewInfo
            CustomData: 'd
            Viewables: LinenViewable<'d> list
            Listeners: LinenListener list
        }
    
    type LinenDrawInfo<'d> =
        {
            Flax: FlaxViewInfo
            CustomData: 'd
            Viewables: LinenViewable<'d> list
        }

    type LinenMessage<'d>
        = SetLinenView of LinenView<'d>
        | SetCustomData of 'd
        | GetDrawingInfo of AsyncReplyChannel<LinenDrawInfo<'d>>
        | GetListeners of AsyncReplyChannel<LinenListener list>
    
    type ScrollState =
        {
            WheelDelta: Vector2
            TimeDelta: float32
        }