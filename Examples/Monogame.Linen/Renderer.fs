namespace Monogame.Linen

open Flax.Models
open Flax.Helpers
open Flax.ColorModule
open Flax.ElementContextModels
open Microsoft.Xna.Framework
open Microsoft.Xna.Framework.Graphics

type MonogameRendererContext = SpriteBatch

module Renderer =

    let mgColor (flaxColor: Flax.ColorModule.Color) =
        new Color(flaxColor.R, flaxColor.G, flaxColor.B, flaxColor.A)

    let boxToRec box =
        new Rectangle (int box.X, int box.Y, int box.Width, int box.Height)

    let beginSprite (spriteBatch: SpriteBatch) rasterizerState =
        match rasterizerState with
        | None ->
            spriteBatch.Begin (SpriteSortMode.Immediate, BlendState.AlphaBlend, SamplerState.LinearClamp, DepthStencilState.Default)
        | Some rast ->
            spriteBatch.Begin (SpriteSortMode.Immediate, BlendState.AlphaBlend, SamplerState.LinearClamp, DepthStencilState.Default, rast)
    
    let drawRectangle (context: MonogameRendererContext) box (rectData: RectangleData) =

        let isRounded 
            =  rectData.CornerRadius.BottomLeft > 0f
            || rectData.CornerRadius.BottomRight > 0f
            || rectData.CornerRadius.TopLeft > 0f
            || rectData.CornerRadius.TopRight > 0f
        
        match isRounded with
        | false ->
            let topLeft = new Vector2(box.X, box.Y)
            let topRight = new Vector2((box.X + box.Width), box.Y)
            let bottomRight = new Vector2 ((box.X + box.Width), (box.Y + box.Height))
            let bottomLeft = new Vector2(box.X, (box.Y + box.Height))

            let blankTexture = new Texture2D (context.GraphicsDevice, 1, 1)
            blankTexture.SetData<Color> [| Color.White |]

            let basicEffect = new BasicEffect(context.GraphicsDevice)
            basicEffect.VertexColorEnabled <- true
            basicEffect.LightingEnabled <- false
            basicEffect.TextureEnabled <- true
            basicEffect.FogEnabled <- false
            basicEffect.Texture <- blankTexture

            context.GraphicsDevice.BlendState <- BlendState.NonPremultiplied
            context.GraphicsDevice.DepthStencilState <- DepthStencilState.None
            context.GraphicsDevice.RasterizerState <- RasterizerState.CullNone
            context.GraphicsDevice.SamplerStates[0] <- SamplerState.LinearWrap

            let viewport = context.GraphicsDevice.Viewport
            let transformation = Matrix.CreateOrthographicOffCenter(0f, (float32 viewport.Width), (float32 viewport.Height), 0f, 0f, 1f)

            let color =
                rectData.BackgroundColor
                |> Option.map mgColor
                |> Option.defaultValue Color.Transparent

            basicEffect.CurrentTechnique.Passes[0].Apply()
            let vertexBuffer = new VertexBuffer(context.GraphicsDevice, VertexPositionColorTexture.VertexDeclaration, 2048, BufferUsage.WriteOnly);
            let vertices =
                [|
                    topLeft;
                    topRight;
                    bottomRight;
                    bottomLeft
                |]
                |> Array.map (fun pos ->
                    new VertexPositionColorTexture(
                        Vector3.Transform(new Vector3 (pos.X, pos.Y, 0f), transformation), 
                        new Color(color.PackedValue), 
                        vec 0f 0f)
                )
            vertexBuffer.SetData(vertices)
            context.GraphicsDevice.SetVertexBuffer(vertexBuffer)
            let indexBuffer = new IndexBuffer(context.GraphicsDevice, IndexElementSize.ThirtyTwoBits, 2048, BufferUsage.WriteOnly)
            indexBuffer.SetData ([|
                0;1;2;
                0;2;3;
            |])
            context.GraphicsDevice.Indices <- indexBuffer
            context.GraphicsDevice.DrawIndexedPrimitives(PrimitiveType.TriangleList, 0, 0, 2)

            // context.Begin ()

            // context.Draw(blankTexture, boxToRec box, color)
            // context.End ()
        | true ->
            ()

    let renderCommand (context: MonogameRendererContext) cmd =
        let box = cmd.BoundingBox
        let position = vec box.X box.Y
        let size = vec box.Width box.Height

        match cmd.RenderType with
        | Rectangle data ->
            drawRectangle context box data
        | Border borderData ->
            ()
        | Text data ->
            ()
        | Image img ->
            ()
        | CustomDisplay data ->
            data.Handler box
        | ScissorStart ->
            ()
            // context.End()
            // let rast = new RasterizerState (ScissorTestEnable = true)
            // let targetRect = boxToRec box
            // context.GraphicsDevice.ScissorRectangle <- targetRect
            // beginSprite context (Some rast)
        | ScissorEnd ->
            ()
            // context.End ()
            // beginSprite context None

    let render (context: MonogameRendererContext) cmds =
        //beginSprite context None

        cmds
        |> List.iter (renderCommand context)

        //context.End()