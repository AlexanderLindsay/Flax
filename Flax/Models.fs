module Flax.Models

open ColorModule

type BoundingBox = {
    X: float32
    Y: float32
    Width: float32
    Height: float32
}

type FlaxOptions = 
    {
        DebugWidth: int;
        DebugPropertiesHeight: int;
        DebugColors: DebugColors;
    } 
and DebugColors =
    {
        BackgroundColor: Color;
        HoverColor: Color;
        EvenRowColor: Color;
        OddRowColor: Color;
        BorderColor: Color;
        TextColor: Color;
        SubtitleColor: Color;
        SelectedDebugInnerColor: Color;
        SelectedDebugOuterColor: Color;
        RectangleTypeColor: Color;
        BorderTypeColor: Color;
        TextTypeColor: Color;
        ImageTypeColor: Color;
    }

let defaultDebugColors = 
    {
        BackgroundColor = Colors.Custom 68 17 81 255;
        HoverColor = Colors.Custom 125 125 125 255;
        EvenRowColor = Colors.Custom 20 20 20 255;
        OddRowColor = Colors.Custom 75 75 75 255;
        BorderColor = Colors.Custom 200 200 200 255;
        TextColor = Colors.Custom 200 200 200 255;
        SubtitleColor = Colors.Custom 150 150 150 255;
        SelectedDebugInnerColor = Colors.Custom 200 25 25 255;
        SelectedDebugOuterColor = Colors.Custom 200 200 200 255;
        RectangleTypeColor = Colors.Custom 240 140 40 255;
        BorderTypeColor = Colors.Custom 40 140 240 255;
        TextTypeColor = Colors.Custom 240 40 240 255;
        ImageTypeColor = Colors.Custom 80 245 40 255;
    }

let defaultFlaxOptions =
    {
        DebugWidth = 400;
        DebugPropertiesHeight = 300;
        DebugColors = defaultDebugColors
    }