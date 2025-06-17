module Flax.Element
open Attributes
open ColorModule

type ElementId = int

type ContainerElement =
    {
        Children: Element list
        Config: ElementConfig
        BackgroundColor: Color
    }
and TextElement =
    {
        Config: TextElementConfig
        Text: string
        FontId: string
    }
and ElementType
    = Container of ContainerElement
    | TextElement of TextElement
and Element =
    {
        SequenceNumber: int
        Id: ElementId
        Width: float32
        Height: float32
        ElementType: ElementType
    }

let element config sequenceNumber id =
    let container = 
        {
            Children = []
            Config = config
            BackgroundColor = config.BackgroundColor
        }

    {
        SequenceNumber = sequenceNumber;
        Id = id;
        Width = 0f
        Height = 0f
        ElementType = Container container
    }

let text config sequenceNumber text id=
    let txt = 
        {
            Config = config;
            Text = text;
            FontId = config.FontId;
        }
    {
        SequenceNumber = sequenceNumber;
        Id = id;
        Width = 0f
        Height = 0f
        ElementType = TextElement txt
    }

let buildId (id: string) : ElementId =
    id.GetHashCode()

let buildChildId (parentId: int) (index: int) : ElementId =
    System.HashCode.Combine(parentId, index) + 1