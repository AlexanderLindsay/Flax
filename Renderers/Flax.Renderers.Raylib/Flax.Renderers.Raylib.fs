module Flax.Renderers.Raylib

open System.Numerics
open Raylib_cs
open Flax.Models
open Flax.Helpers
open Flax.Attributes.Models
open Flax.ColorModule
open Flax.ElementContextModels

type StoredFont = {
    Font: Raylib_cs.Font
    Size: float32
    Spacing: float32
}

type StoredImage = {
    Texture: Texture2D
}

type Store<'K, 'V> when 'K: comparison  = {
    Values: Map<'K, 'V>;
    DefaultValue: 'V
}

type FontStore = Store<string, StoredFont>
type ImageStore = Store<ImageId, StoredImage>

let buildStore defaultValue =
    {
        Values = Map.empty
        DefaultValue = defaultValue
    }

let storeValue id value store =
    { store with Values = Map.add id value store.Values }

let retrieveValue id store =
    store.Values
    |> Map.tryFind id
    |> Option.defaultValue store.DefaultValue

let bundleFont font size spacing =
    {
        Font = font
        Size = size
        Spacing = spacing
    }

let bundleImage texture =
    {
        Texture = texture
    }

let buildFontStore defaultFont : FontStore =
    buildStore defaultFont

let storeFont id font store : FontStore =
    storeValue id font store

let getFont id store : StoredFont =
    retrieveValue id store

let buildImageStore defaultImage : ImageStore =
    buildStore defaultImage

let storeImage id image store  : ImageStore=
    storeValue id image store

let getImage id store : StoredImage =
    retrieveValue id store

let fromCBool cbool : bool =
    CBool.op_Implicit cbool

let rectangle position size=
    Raylib_cs.Rectangle (position, size)

let color (color: Color) = 
    Raylib_cs.Color (color.R, color.G, color.B, color.A)

let scissorStart x y width height =
    Raylib.BeginScissorMode (x, y, width, height)

let scissorEnd () =
    Raylib.EndScissorMode ()

let drawBorders box borderData =
    let border = borderData.Borders
    let cornerRadius = borderData.CornerRadius

    // draw left border
    if border.LeftBorder.BorderWidth > 0us && border.LeftBorder.BorderColor <> Colors.Transparent then
        Raylib.DrawRectangle(
            int box.X,
            int <| box.Y + cornerRadius.TopLeft,
            int border.LeftBorder.BorderWidth,
            int <| box.Height - cornerRadius.TopLeft - cornerRadius.BottomLeft,
            color border.LeftBorder.BorderColor)
        
    // draw top border
    if border.TopBorder.BorderWidth > 0us && border.TopBorder.BorderColor <> Colors.Transparent then
        Raylib.DrawRectangle(
            int <| box.X + cornerRadius.TopLeft,
            int <| box.Y,
            int box.Width - int cornerRadius.TopLeft - int cornerRadius.TopRight,
            int border.TopBorder.BorderWidth, 
            color border.TopBorder.BorderColor)

    // draw right border
    if border.RightBorder.BorderWidth > 0us && border.RightBorder.BorderColor <> Colors.Transparent then
        Raylib.DrawRectangle(
            int <| box.X + box.Width - float32 border.RightBorder.BorderWidth,
            int <| box.Y + cornerRadius.TopRight,
            int border.RightBorder.BorderWidth,
            int <| box.Height - cornerRadius.TopLeft - cornerRadius.BottomLeft,
            color border.RightBorder.BorderColor)

    // draw bottom border
    if border.BottomBorder.BorderWidth > 0us && border.BottomBorder.BorderColor <> Colors.Transparent then
        Raylib.DrawRectangle(
            int <| box.X + cornerRadius.BottomLeft,
            int <| box.Y + box.Height - float32 border.BottomBorder.BorderWidth,
            int box.Width - int cornerRadius.TopLeft - int cornerRadius.TopRight,
            int border.BottomBorder.BorderWidth, 
            color border.BottomBorder.BorderColor)
        
    //Top Left Corner
    if cornerRadius.TopLeft > 0f then
        Raylib.DrawRing(
            vec (box.X + cornerRadius.TopLeft) (box.Y + cornerRadius.TopLeft),
            cornerRadius.TopLeft - float32 border.TopBorder.BorderWidth,
            cornerRadius.TopLeft,
            180f, 270f, 10, color border.LeftBorder.BorderColor )

    //Top Right Corner
    if cornerRadius.TopRight > 0f then
        Raylib.DrawRing(
            vec (box.X + box.Width - cornerRadius.TopRight) (box.Y + cornerRadius.TopRight),
            cornerRadius.TopRight - float32 border.TopBorder.BorderWidth,
            cornerRadius.TopRight,
            270f, 360f, 10, color border.TopBorder.BorderColor )

    //Bottom Right Corner
    if cornerRadius.BottomRight > 0f then
        Raylib.DrawRing(
            vec (box.X + box.Width - cornerRadius.BottomRight) (box.Y + box.Height - cornerRadius.BottomRight),
            cornerRadius.BottomRight - float32 border.BottomBorder.BorderWidth,
            cornerRadius.BottomRight,
            0.1f, 90f, 10, color border.RightBorder.BorderColor )

    //Bottom Left Corner
    if cornerRadius.BottomLeft > 0f then
        Raylib.DrawRing(
            vec (box.X + cornerRadius.BottomLeft) (box.Y + box.Height - cornerRadius.BottomLeft),
            cornerRadius.BottomLeft - float32 border.BottomBorder.BorderWidth,
            cornerRadius.BottomLeft,
            90f, 180f, 10, color border.BottomBorder.BorderColor )

let DrawRectangle (box: BoundingBox) data =
    data.BackgroundColor
    |> Option.iter (fun bc ->
        let color = color bc

        let anyRoundedCorners =
            ( data.CornerRadius.TopLeft
            + data.CornerRadius.TopRight
            + data.CornerRadius.BottomLeft
            + data.CornerRadius.BottomRight
            ) > 0f
        
        match anyRoundedCorners with
        | true ->

            //topleft corner (side, top, inner) offsets
            let topLeftS = vec 0f data.CornerRadius.TopLeft
            let topLeftT = vec data.CornerRadius.TopLeft 0f
            let topLeftI = vec data.CornerRadius.TopLeft data.CornerRadius.TopLeft

            //topright corner (side, inner) offsets
            let topRightI = vec -data.CornerRadius.TopRight data.CornerRadius.TopRight

            //botleft corner (inner) offsets
            let botLeftI = vec data.CornerRadius.BottomLeft -data.CornerRadius.BottomLeft

            //topright corner (inner) offsets
            let botRightI = vec -data.CornerRadius.BottomRight -data.CornerRadius.BottomRight

            //corners
            let topLeft = vec box.X box.Y
            let topRight = vec <| box.X + box.Width <| box.Y
            let botLeft = vec box.X <| box.Y + box.Height
            let botRight = vec <| box.X + box.Width <| box.Y + box.Height

            // draw circles
            Raylib.DrawCircleV (topLeft + topLeftI, data.CornerRadius.TopLeft, color)
            Raylib.DrawCircleV (topRight + topRightI, data.CornerRadius.TopRight, color)
            Raylib.DrawCircleV (botLeft + botLeftI, data.CornerRadius.BottomLeft, color)
            Raylib.DrawCircleV (botRight + botRightI, data.CornerRadius.BottomRight, color)

            //rect widths and heights
            let topRecHeight = max data.CornerRadius.TopLeft data.CornerRadius.TopRight
            let botRecHeight = max data.CornerRadius.BottomLeft data.CornerRadius.BottomRight
            let leftRecWidth = max data.CornerRadius.TopLeft data.CornerRadius.BottomLeft
            let rightRecWidth = max data.CornerRadius.TopRight data.CornerRadius.BottomRight

            //draw rects
            let topRec = 
                rectangle (topLeft + topLeftT) 
                <| vec (box.Width - data.CornerRadius.TopLeft - data.CornerRadius.TopRight) topRecHeight
            Raylib.DrawRectangleRec (topRec, color)

            let botRec = 
                rectangle (botLeft + vec data.CornerRadius.BottomLeft -botRecHeight) 
                <| vec (box.Width - data.CornerRadius.BottomLeft - data.CornerRadius.BottomRight) botRecHeight
            Raylib.DrawRectangleRec (botRec, color)

            let leftRec = 
                rectangle (topLeft + topLeftS) 
                <| vec leftRecWidth (box.Height - data.CornerRadius.TopLeft - data.CornerRadius.BottomLeft)
            Raylib.DrawRectangleRec (leftRec, color)

            let rightRec = 
                rectangle (topRight + vec -rightRecWidth data.CornerRadius.TopRight) 
                <| vec rightRecWidth (box.Height - data.CornerRadius.TopRight - data.CornerRadius.BottomRight)
            Raylib.DrawRectangleRec (rightRec, color)

            let innerRec = 
                rectangle (topLeft + topLeftI) <| vec (box.Width - leftRecWidth - rightRecWidth) (box.Height - topRecHeight - botRecHeight)
            Raylib.DrawRectangleRec (innerRec, color)

        | false ->
            let position = vec box.X box.Y
            let size = vec box.Width box.Height
            let rectangle = rectangle position size
            Raylib.DrawRectangleRec (rectangle, color)
    )

let renderFlax storedFonts storedImages renderCommand =
    let box = renderCommand.BoundingBox
    let position = vec box.X box.Y
    let size = vec box.Width box.Height

    match renderCommand.RenderType with
    | Rectangle data ->
        DrawRectangle box data
    | Border borderData ->
        drawBorders box borderData
    | Text data ->
        let font = getFont data.FontId storedFonts
        Raylib.DrawTextEx (font.Font, data.Text, position,
            font.Size, font.Spacing, color data.TextColor)
    | Image img ->
        let data = getImage img.ImageId storedImages
        let texture = data.Texture
        let source =
            rectangle (vec 0f 0f) (vec <| float32 texture.Width <| float32 texture.Height)
        
        let dest =
            rectangle (vec box.X box.Y) (vec box.Width box.Height)
        
        let origin = vec 0f 0f
        
        let tint =
            img.ImageTint
            |> Option.defaultValue (Colors.Custom 255 255 255 255)
            |> color
        Raylib.DrawTexturePro (texture, source, dest, origin, 0f, tint)
    | CustomDisplay data ->
        data.Handler box
    | ScissorStart ->
        scissorStart 
        <| int box.X 
        <| int box.Y 
        <| int box.Width 
        <| int box.Height
    | ScissorEnd ->
        scissorEnd ()

let buildButtonState current previous =
    match previous with
    | None ->
        if current then PressedThisFrame else Released
    | Some p ->
        match (current, p) with
        | (true, PressedThisFrame) -> Pressed
        | (true, Pressed) -> Pressed
        | (true, Released) -> PressedThisFrame
        | (true, ReleasedThisFrame) -> PressedThisFrame
        | (false, Pressed) -> ReleasedThisFrame
        | (false, PressedThisFrame) -> ReleasedThisFrame
        | (false, ReleasedThisFrame) -> Released
        | (false, Released) -> Released

let buildPointerState previous =
    let posVec = Raylib.GetMousePosition()
    let position = new Vector2(posVec.X, posVec.Y)

    let isLeftDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Left)
        |> fromCBool
    let isRightDown = 
        Raylib.IsMouseButtonDown(Raylib_cs.MouseButton.Right)
        |> fromCBool

    let leftState =
        previous
        |> Option.map (fun p -> p.LeftButtonState)
        |> buildButtonState isLeftDown
    let rightState =
        previous
        |> Option.map (fun p -> p.RightButtonState)
        |> buildButtonState isRightDown 
    
    {
        Position = position;
        LeftButtonState = leftState;
        RightButtonState = rightState;
    }