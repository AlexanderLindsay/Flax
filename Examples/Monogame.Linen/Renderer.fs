namespace Monogame.Linen

open Flax
open Flax.Models
open Flax.Helpers
open Flax.ElementContextModels
open Microsoft.Xna.Framework
open Microsoft.Xna.Framework.Graphics

type MonogameRendererContext = 
    {
        BlankTexture: Texture2D
        MissingTexture: Texture2D
        SpriteBatch: SpriteBatch
    }

type Batch =
    {
        TextureKey: string
        Vertices: VertexPositionColorTexture list
        Indices: int list
    }

type RenderInfo =
    {
        GeneratedTextures: string list
        Textures: Map<string, Texture2D>
        Transformation: Matrix
        Batches: Batch list
        CurrentBatch: Batch
    }

module Renderer =

    let addToBatch (transformation: Matrix) (vertices: VertexPositionColorTexture list) (relativeIndices: int list) batch =
        let initialIndex = batch.Vertices.Length

        let transformed =
            vertices
            |> List.map (fun vert ->
                let position = Vector3.Transform(vert.Position, transformation)
                new VertexPositionColorTexture ( position, vert.Color, vert.TextureCoordinate)
            )
        
        let indices =
            relativeIndices
            |> List.map (fun i -> i + initialIndex)

        { batch with
            Vertices = batch.Vertices @ transformed
            Indices = batch.Indices @ indices
        }
    
    let addTexture generated textureKey texture state =
        let alreadyAdded = 
            state.Textures
            |> Map.containsKey textureKey
        match alreadyAdded with
        | true -> state
        | false ->
            let textures =
                state.Textures
                |> Map.add textureKey texture
            let generatedList =
                match generated with
                | false -> state.GeneratedTextures
                | true -> textureKey :: state.GeneratedTextures
            { state with 
                Textures = textures 
                GeneratedTextures = generatedList
            }

    let addVertices textureKey (vertices: VertexPositionColorTexture list) (relativeIndices: int list) state =
        match state.CurrentBatch.TextureKey = textureKey with
        | true ->
            let currentBatch = 
                state.CurrentBatch
                |> addToBatch state.Transformation vertices relativeIndices
            { state with CurrentBatch = currentBatch }
        | false ->
            let batches = state.Batches @ [state.CurrentBatch]
            let currentBatch =
                {
                    TextureKey = textureKey
                    Vertices = []
                    Indices = []
                }
                |> addToBatch state.Transformation vertices relativeIndices
            { state with 
                Batches = batches
                CurrentBatch = currentBatch
            }

    let mgColor (flaxColor: ColorModule.Color) =
        new Color(flaxColor.R, flaxColor.G, flaxColor.B, flaxColor.A)

    let boxToRec box =
        new Rectangle (int box.X, int box.Y, int box.Width, int box.Height)

    let beginSprite (spriteBatch: SpriteBatch) rasterizerState =
        match rasterizerState with
        | None ->
            spriteBatch.Begin (SpriteSortMode.Immediate, BlendState.AlphaBlend, SamplerState.LinearClamp, DepthStencilState.Default)
        | Some rast ->
            spriteBatch.Begin (SpriteSortMode.Immediate, BlendState.AlphaBlend, SamplerState.LinearClamp, DepthStencilState.Default, rast)
    
    let drawRectangle state box (rectData: RectangleData) =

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

            let color =
                rectData.BackgroundColor
                |> Option.map mgColor
                |> Option.defaultValue Color.Transparent

            let vertices =
                [
                    topLeft;
                    topRight;
                    bottomRight;
                    bottomLeft
                ]
                |> List.map (fun pos ->
                    new VertexPositionColorTexture(
                        new Vector3 (pos.X, pos.Y, 0f), 
                        new Color(color.PackedValue), 
                        vec 0f 0f)
                )

            let indices = 
                [
                    0;1;2;
                    0;2;3;
                ]

            state
            |> addVertices "blank" vertices indices
        | true ->
            state
    
    let renderBatch graphicsDevice missingTexture textures batch =
        let indicesCount = batch.Indices.Length
        let texture =
            textures
            |> Map.tryFind batch.TextureKey
            |> Option.defaultValue missingTexture

        match indicesCount with
        | ic when ic > 0 ->
            let basicEffect = new BasicEffect(graphicsDevice)
            basicEffect.VertexColorEnabled <- true
            basicEffect.LightingEnabled <- false
            basicEffect.TextureEnabled <- true
            basicEffect.FogEnabled <- false
            basicEffect.Texture <- texture

            graphicsDevice.BlendState <- BlendState.NonPremultiplied
            graphicsDevice.DepthStencilState <- DepthStencilState.None
            graphicsDevice.RasterizerState <- RasterizerState.CullNone
            graphicsDevice.SamplerStates[0] <- SamplerState.LinearWrap

            basicEffect.CurrentTechnique.Passes[0].Apply()

            let vertexBuffer = new VertexBuffer(graphicsDevice, VertexPositionColorTexture.VertexDeclaration, 2048, BufferUsage.WriteOnly);
            vertexBuffer.SetData(
                batch.Vertices
                |> List.toArray
            )
            graphicsDevice.SetVertexBuffer(vertexBuffer)

            let indexBuffer = new IndexBuffer(graphicsDevice, IndexElementSize.ThirtyTwoBits, 2048, BufferUsage.WriteOnly)
            indexBuffer.SetData (
                batch.Indices
                |> List.toArray
            )
            graphicsDevice.Indices <- indexBuffer

            let count = indicesCount / 3 // 3 indices per triangle
            graphicsDevice.DrawIndexedPrimitives(PrimitiveType.TriangleList, 0, 0, count)
        | _ -> ()

    let renderVertices (context: MonogameRendererContext) state =
        let graphicsDevice = context.SpriteBatch.GraphicsDevice
        (state.Batches @ [state.CurrentBatch])
        |> List.iter (renderBatch graphicsDevice context.MissingTexture state.Textures)

    let renderCommand (context: MonogameRendererContext) state cmd =
        let box = cmd.BoundingBox
        let position = vec box.X box.Y
        let size = vec box.Width box.Height

        match cmd.RenderType with
        | Rectangle data ->
            drawRectangle state box data
        | Border borderData ->
            state
        | Text data ->
            state
        | Image img ->
            state
        | CustomDisplay data ->
            data.Handler box
            state
        | ScissorStart ->
            state
            // context.End()
            // let rast = new RasterizerState (ScissorTestEnable = true)
            // let targetRect = boxToRec box
            // context.GraphicsDevice.ScissorRectangle <- targetRect
            // beginSprite context (Some rast)
        | ScissorEnd ->
            state
            // context.End ()
            // beginSprite context None

    let render (context: MonogameRendererContext) cmds =

        let viewport = context.SpriteBatch.GraphicsDevice.Viewport
        let transformation = Matrix.CreateOrthographicOffCenter(0f, (float32 viewport.Width), (float32 viewport.Height), 0f, 0f, 1f)

        let state =
            {
                Transformation = transformation
                Textures = 
                    Map.empty
                    |> Map.add "blank" context.BlankTexture
                GeneratedTextures = []
                Batches = []
                CurrentBatch = 
                    {
                        TextureKey = "blank"
                        Vertices = []
                        Indices = []
                    }
            }

        cmds
        |> List.fold (renderCommand context) state
        |> renderVertices context