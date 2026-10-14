module Flax.Element

open Attributes.Configs

type ElementId =
    {
        SequenceNumber: int;
        Name: string option;
    }
and ElementType
    = Container of ContainerElementConfig
    | TextElement of TextElementConfig
    | ImageElement of ImageElementConfig
and ElementDimensions =
    {
        Width: float32
        MinWidth: float32
        Height: float32
        MinHeight: float32
    }
and Element =
    {
        ElementId: ElementId
        Dimensions: ElementDimensions
        ElementType: ElementType
    }

let emptyDimensions () =
    {
        Width = 0f
        MinWidth = 0f
        Height = 0f
        MinHeight = 0f
    }

let initWidthDimensions leftRightPadding =
    {
        Width = leftRightPadding;
        MinWidth = leftRightPadding;
        Height = 0f;
        MinHeight = 0f;
    }

let initHeightDimensions topBottomPadding =
    {
        Width = 0f;
        MinWidth = 0f;
        Height = topBottomPadding;
        MinHeight = topBottomPadding;
    }

let element config id =
    {
        ElementId = id;
        Dimensions = emptyDimensions ();
        ElementType = Container config
    }

let text config text id width minWidth height =
    let txt = 
        { config with
            RawText = text;
            Text = text;
            Width = width;
            MinWidth = minWidth;
            Height = height;
        }
    {
        ElementId = id;
        Dimensions = {
            Width = width;
            MinWidth = minWidth;
            Height = height;
            MinHeight = height;
        }
        ElementType = TextElement txt
    }

let image (config: ImageElementConfig) id =
    {
        ElementId = id;
        Dimensions = {
            Width = config.Width;
            MinWidth = config.Width;
            Height = config.Height;
            MinHeight = config.Height;
        };
        ElementType = ImageElement config;
    }

let createId sequenceNumber name =
    {
        SequenceNumber = sequenceNumber;
        Name = name;
    }