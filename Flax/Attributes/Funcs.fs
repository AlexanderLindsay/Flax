module Flax.Attributes.Funcs

open Models
open Configs

let updateLayout update config =
    { config with Layout = update config.Layout }

let updateFloating update config =
    let floating' =
        config.Floating
        |> Option.map update
        |> Option.defaultWith (fun () ->
            emptyFloatingConfig
            |> update
        )
        |> Some
    { config with Floating = floating' }

let handleAttributes config attribute =
    match attribute with
    | Attributes.Id idString ->
        { config with ContainerElementConfig.Id = Some idString }
    | Attributes.Sizing size ->
        config
        |> updateLayout (fun l -> { l with Sizing = size })
    | Direction dr ->
        config
        |> updateLayout (fun l -> { l with Direction = dr })
    | Padding pad ->
        config
        |> updateLayout (fun l -> { l with Padding = pad })
    | Gap gap -> 
        config
        |> updateLayout (fun l -> { l with Gap = gap })
    | ChildAlignmentX cax ->
        config
        |> updateLayout (fun l -> { l with ChildAlignment = { l.ChildAlignment with X = cax } })
    | ChildAlignmentY cay ->
        config
        |> updateLayout (fun l -> { l with ChildAlignment = { l.ChildAlignment with Y = cay } })
    | AspectRatio ratio ->
        config
        |> updateLayout (fun l -> { l with AspectRatio = ratio })
    | BackgroundColor color ->
        { config with BackgroundColor = Some color }
    | Borders borderData ->
        { config with Borders = borderData }
    | Attributes.CornerRadius cr ->
        { config with CornerRadius = cr }
    | OnHover handler ->
        { config with OnHover = Some handler }
    | OnExit handler ->
        { config with OnExit = Some handler }
    | OnClick (button, clickType, handler) ->
        { config with OnClick = config.OnClick @ [(button, clickType, handler)] }
    | ParentId parentId ->
        config
        |> updateFloating (fun f -> { f with ParentId = parentId })
    | Offset offset ->
        config
        |> updateFloating (fun f -> { f with Offset = offset })
    | Expand expand ->
        config
        |> updateFloating (fun f -> { f with Expand = expand })
    | ZIndex zindex ->
        config
        |> updateFloating (fun f -> { f with ZIndex = zindex })
    | AttachPointTarget target ->
        config
        |> updateFloating (fun f -> { f with AttachPointTarget = target })
    | AttachPointElement element ->
        config
        |> updateFloating (fun f -> { f with AttachPointElement = element })
    | AttachTo attachTo ->
        config
        |> updateFloating (fun f -> { f with AttachTo = attachTo })
    | CaptureMode mode ->
        config
        |> updateFloating (fun f -> { f with CaptureMode = mode })
    | ClipHorizontal ->
        { config with ClipHorizontal = true }
    | ClipVertical ->
        { config with ClipVertical = true }
    | Custom handler ->
        { config with Custom = Some handler }
    | HoverAttributes attributes ->
        { config with HoverAttributes = attributes }

let buildContainerConfig attributes =
    attributes
    |> List.fold handleAttributes emptyContainerConfig

let overrideContainerConfig existingConfig attributes =
    attributes
    |> List.fold handleAttributes existingConfig

let buildTextConfig attributes =
    attributes
    |> List.fold (fun tec attribute -> 
        match attribute with
        | TextAttributes.Id idString ->
            { tec with TextElementConfig.Id = Some idString }
        | FontId fontId ->
            { tec with FontId = fontId }
        | TextColor color ->
            { tec with TextColor = color }
        | WrapMode mode ->
            { tec with WrapMode = mode }
    ) emptyTextConfig

let buildImageConfig image attributes =
    let config = { emptyImageConfig with ImageId = image }

    attributes
    |> List.fold (fun img attribute ->
        match attribute with
        | Id idString ->
            { img with ImageElementConfig.Id = Some idString }
        | ImageTint color ->
            { img with ImageTint = Some color }
        | CornerRadius cornerRadius ->
            { img with CornerRadius = cornerRadius }
        | ImageSize (width, height) ->
            { img with Width = width; Height = height }
    ) config