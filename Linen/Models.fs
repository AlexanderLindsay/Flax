namespace Linen

open System.Numerics
open Flax.ElementBuilder
open Flax.Element

module Models =

    type LinenItem<'d, 'l> =
        | Viewable of LinenViewable<'d>
        | InputListener of LinenListener<'l>
    and LinenViewable<'d> =
        | DrawBefore of ('d -> unit)
        | DrawAfter of ('d -> unit)
    and LinenListener<'l> =
        {
            Listen: 'l -> (*ElementId list ->*) bool
            OnRespond: 'l -> (*ElementId list ->*) unit
        }
    
    type FlaxViewInfo =
        {
            FlaxNode: Node option;
            IsDebug: bool;
            Coor: Vector2 option;
        }
    
    type LinenView<'d,'l> =
        {
            Flax: FlaxViewInfo
            Items: LinenItem<'d,'l> list
        }

    type LinenLoopModel<'d, 'l> =
        {
            Flax: FlaxViewInfo
            CustomData: 'd
            Viewables: LinenViewable<'d> list
            Listeners: LinenListener<'l> list
        }
    
    type LinenDrawInfo<'d> =
        {
            Flax: FlaxViewInfo
            CustomData: 'd
            Viewables: LinenViewable<'d> list
        }

    type LinenMessage<'d, 'l>
        = SetLinenView of LinenView<'d, 'l>
        | SetCustomData of 'd
        | GetDrawingInfo of AsyncReplyChannel<LinenDrawInfo<'d>>
        | GetListeners of AsyncReplyChannel<LinenListener<'l> list>
    
    type ScrollState =
        {
            WheelDelta: Vector2
            TimeDelta: float32
        }