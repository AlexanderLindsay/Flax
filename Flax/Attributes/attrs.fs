module Flax.Attributes.Setup

open Flax.Attributes.Models
open Flax.Attributes.Builders

module attrs =
    let id str =
        Attributes.Id str
    
    let alignX (alignment: AlignmentX) =
        ChildAlignmentX alignment

    let alignY (alignment: AlignmentY) =
        ChildAlignmentY alignment
    
    let gap gap =
        Gap gap
    
    let aspectRatio ratio =
        AspectRatio ratio
    
    let direction direction =
        Direction direction
    
    let offset offset =
        Offset offset

    let expand expand =
        Expand expand
    
    let attachTargetId targetId =
        ParentId targetId

    let ZIndex zindex =
        ZIndex zindex
    
    let attachPointTarget attachPoint =
        AttachPointTarget attachPoint

    let attachPointElement attachPoint =
        AttachPointElement attachPoint
    
    let captureMode mode =
        CaptureMode mode
    
    let attachTo attach =
        AttachTo attach
    
    let backgroundColor color =
        BackgroundColor color
    
    let onHover hoverHandler =
        OnHover hoverHandler

    let onExit exitHandler =
        OnExit exitHandler
    
    let custom handler =
        Custom handler
    
    let clipHorizontal =
        ClipHorizontal
    
    let clipVertical =
        ClipVertical
    
    let border = BorderBuilder ()

    let cornerRadius = CornerRadiusBuilder (fun cr -> Attributes.CornerRadius cr)
    
    let size = SizingBuilder ()

    let pad = PaddingBuilder ()

    let hover attributes =
        HoverAttributes attributes

module txt =
    let fontId fontId =
        FontId fontId
    
    let fontColor color =
        TextColor color

module img =
    let imageSize width height =
        ImageSize (width, height)

    let cornerRadius = CornerRadiusBuilder (fun cr -> ImageAttributes.CornerRadius cr)