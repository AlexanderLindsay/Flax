module Flax.Attributes.Setup

open Models
open Builders

/// Holds attributes for the main flax elements.
module attrs =
    ///Give the element an Id
    let id str =
        Attributes.Id str
    
    /// Align the child elements in the horizontal direction.
    let alignX (alignment: AlignmentX) =
        ChildAlignmentX alignment

    /// Align the child elements in the vertical direction.
    let alignY (alignment: AlignmentY) =
        ChildAlignmentY alignment
    
    /// Add a gap between child elements.
    let gap gap =
        Gap gap
    
    /// Set an aspect ratio, links the width and the height, for the element.
    let aspectRatio ratio =
        AspectRatio ratio
    
    /// Set a layout direction, LeftToRight or TopToBottom, for the child elements.
    let direction direction =
        Direction direction
    
    /// Set the offset for element if it is floating.
    let offset offset =
        Offset offset

    /// Set how much a floating element expands.
    let expand expand =
        Expand expand
    
    /// Attach the floating element to the given target element.
    let attachTargetId targetId =
        ParentId targetId

    /// Set the ZIndex for the floating element, controls the order elements are shown on the screen.
    let ZIndex zindex =
        ZIndex zindex
    
    /// Set where on the target the floating element is attached to.
    let attachPointTarget attachPoint =
        AttachPointTarget attachPoint

    /// Set where on the floating element it attaches to the target element.
    let attachPointElement attachPoint =
        AttachPointElement attachPoint
    
    /// Set how the floating element handles mouse inputs, Capture or Passthrough.
    let captureMode mode =
        CaptureMode mode
    
    /// What element the floating element should attach to: Root, Parent, or ElementWithId.
    /// ElementWithId requires an attachTargetId.
    let attachTo attach =
        AttachTo attach
    
    /// Set the background color for the element.
    let backgroundColor color =
        BackgroundColor color
    
    /// Add a mouse hover handler to the element.
    let onHover hoverHandler =
        OnHover hoverHandler

    /// Add a handler for when the mouse leaves the element.
    let onExit exitHandler =
        OnExit exitHandler
    
    /// Add a handler for when a mouse button is clicked (held/clicked/released)
    let onClick button clickType clickHandler =
        OnClick (button, clickType, clickHandler)
    
    /// Add a method that is called when rendering the element to allow for any custom rendering.
    let custom handler =
        Custom handler
    
    /// Clip any part of the element or its children that extends beyond the bounds of the element, horizontally.
    let clipHorizontal =
        ClipHorizontal
    
    /// Clip any part of the element or its children that extends beyond the bounds of the element, vertically.
    let clipVertical =
        ClipVertical
    
    /// Set up borders for the element.
    /// examples:
    /// attrs.border { All 1us; Color Colors.Black) }
    /// attrs.border { Left 1us; Bottom 5us; Color Colors.Black }
    let border = BorderBuilder ()

    /// Round the corners of the element.
    /// examples:
    /// attrs.cornerRadius { All 5f }
    /// attrs.cornerRadius { TopLeft 5f; BottomRight 2f }
    let cornerRadius = CornerRadiusBuilder (fun cr -> Attributes.CornerRadius cr)
    
    /// Set the size of the element.
    /// example:
    /// attrs.size { Width (fit 50f 500f); Height (percent .5f) }
    let size = SizingBuilder ()

    /// Set the padding for the element.
    /// examples:
    /// attrs.pad { All 5us }
    /// attrs.pad { X 5us; Y 10us; }
    /// attrs.pad { Left 5us; Top 6us; Right 7us; Bottom 8us; }
    let pad = PaddingBuilder ()

    /// Override other attributes when element is hovered.
    let hover attributes =
        HoverAttributes attributes

/// Holds attributes for the flax text elements.
module txt =
    /// Set the font id for the text element. This font id is passed to and handled by the renderer.
    let fontId fontId =
        FontId fontId
    
    /// Set the font color.
    let fontColor color =
        TextColor color
    
    ///Set the text wrap mode
    let wrap mode =
        WrapMode mode
    
/// Holds attributes for the flax image elements.
module img =
    /// Set the size of the image.
    let imageSize width height =
        ImageSize (width, height)

    /// Round the corners of the image element.
    /// examples:
    /// attrs.cornerRadius { All 5f }
    /// attrs.cornerRadius { TopLeft 5f; BottomRight 2f }
    let cornerRadius = CornerRadiusBuilder (fun cr -> ImageAttributes.CornerRadius cr)