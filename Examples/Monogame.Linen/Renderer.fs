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
        Fonts: Map<string, SpriteFont>
        Images: Map<string, Texture2D>
    }

type Batch
    = VertexBatch of VertexBatch
    | ClipStart of Rectangle
    | ClipEnd
and VertexBatch =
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
        CurrentBatch: VertexBatch
    }

module Renderer =

    let getBatches state =
        state.Batches

    let newBatch state =
        let isEmpty = state.CurrentBatch.Indices.IsEmpty

        match isEmpty with
        | true -> state
        | false ->
            let emptyVertexBatch =
                {
                    TextureKey = "blank"
                    Vertices = []
                    Indices = []
                }
            { state with Batches = state.Batches @ [VertexBatch state.CurrentBatch]; CurrentBatch = emptyVertexBatch }
    
    let setCurrentTexture textureKey state =
        { state with CurrentBatch.TextureKey = textureKey }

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
    
    let addToCurrentBatch transformation vertices relativeIndices state =
        let currentBatch = 
            state.CurrentBatch
            |> addToBatch transformation vertices relativeIndices
        { state with CurrentBatch = currentBatch }
    
    let startClip rect state =
        { state with Batches = state.Batches @ [ClipStart rect]}

    let endClip state =
        { state with Batches = state.Batches @ [ClipEnd]}
    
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
            state
            |> newBatch
            |> setCurrentTexture textureKey
            |> addToCurrentBatch state.Transformation vertices relativeIndices

    let mgColor (flaxColor: ColorModule.Color) =
        new Color(flaxColor.R, flaxColor.G, flaxColor.B, flaxColor.A)
    
    let packColor (color: Color) =
        new Color(color.PackedValue)
    
    let boxToRec box =
        new Rectangle (int box.X, int box.Y, int box.Width, int box.Height)

    let renderVertexBatch graphicsDevice missingTexture textures batch =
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
    
    let renderBatch (graphicsDevice: GraphicsDevice) missingTexture textures batch =
        match batch with
        | ClipStart rect ->
            graphicsDevice.ScissorRectangle <- rect
            graphicsDevice.RasterizerState <- new RasterizerState (ScissorTestEnable = true)
        | ClipEnd ->
            graphicsDevice.RasterizerState <- new RasterizerState (ScissorTestEnable = true)
        | VertexBatch vb ->
            renderVertexBatch graphicsDevice missingTexture textures vb

    let renderVertices (context: MonogameRendererContext) state =
        let graphicsDevice = context.SpriteBatch.GraphicsDevice

        let state' = 
            state
            |> newBatch
        
        state'
        |> getBatches
        |> List.iter (renderBatch graphicsDevice context.MissingTexture state.Textures)

        state'

    let buildRectVerticesIndices box color  =
        let topLeft = (box.X, box.Y), (0f, 0f)
        let topRight = ((box.X + box.Width), box.Y), (1f, 0f)
        let bottomRight = ((box.X + box.Width), (box.Y + box.Height)), (1f, 1f)
        let bottomLeft = (box.X, (box.Y + box.Height)), (0f, 1f)

        let vertices =
            [
                topLeft;
                topRight;
                bottomRight;
                bottomLeft
            ]
            |> List.map (fun ((x,y),(u,v)) ->
                new VertexPositionColorTexture(
                    vec3 x y 0f,
                    (mgColor >> packColor) color, 
                    vec u v)
            )
        let indices = 
            [
                0;1;2;
                0;2;3;
            ]
        vertices,indices
    
    let multi x y =
        x * y

    let buildCircleVerticesIndices (center: System.Numerics.Vector2) radius color =

        let hasRadius = radius > 0f

        match hasRadius with
        | false -> [], []
        | true ->
            let startAngle = 0f
            let endAngle = 360f
            let segments = 16
            let stepLength = (endAngle - startAngle) / (float32 segments)

            let size = 2f * radius

            let circlePoints =
                seq {
                    for i in 0 .. segments do
                        let angle = float32 i * stepLength

                        let x1 =
                            angle + stepLength
                            |> System.Single.DegreesToRadians 
                            |> cos
                            |> multi radius
                        let y1 =
                            angle + stepLength
                            |> System.Single.DegreesToRadians 
                            |> sin
                            |> multi radius
                        yield (x1, y1)
                        let x2 =
                            angle
                            |> System.Single.DegreesToRadians 
                            |> cos
                            |> multi radius
                        let y2 =
                            angle
                            |> System.Single.DegreesToRadians 
                            |> sin
                            |> multi radius
                        yield (x2, y2)
                }
                |> Seq.map (fun (x,y) ->
                    (center.X + x, center.Y + y)
                )
                |> Seq.toList
            
            let vertices =
                [
                    (center.X, center.Y)
                ] @ circlePoints
                |> List.map (fun (x,y) ->
                    let u = 0.5f + (x - center.X) / size
                    let v = 0.5f + (y - center.Y) / size
                    new VertexPositionColorTexture(
                        vec3 x y 0f,
                        (mgColor >> packColor) color, 
                        vec u v)
                )
            
            let indices =
                seq {
                    for i in 0 .. segments do
                        let offset = i * 2
                        yield 0
                        yield offset + 1
                        yield offset + 2
                }
                |> Seq.toList
            
            vertices, indices

    let drawRectangle state box (rectData: RectangleData) =

        let isRounded 
            =  rectData.CornerRadius.BottomLeft > 0f
            || rectData.CornerRadius.BottomRight > 0f
            || rectData.CornerRadius.TopLeft > 0f
            || rectData.CornerRadius.TopRight > 0f

        let color =
            rectData.BackgroundColor
            |> Option.defaultValue ColorModule.Colors.Transparent
        
        match isRounded with
        | false ->
            let vertices,indices = buildRectVerticesIndices box color

            state
            |> addVertices "blank" vertices indices
        | true ->

            // draw circles in corners
            let tlRadius = rectData.CornerRadius.TopLeft
            let tlCenter = vec (box.X + tlRadius) (box.Y + tlRadius)
            let topLeftCorner = buildCircleVerticesIndices tlCenter tlRadius color

            let trRadius = rectData.CornerRadius.TopRight
            let trCenter = vec (box.X + box.Width - trRadius) (box.Y + trRadius)
            let topRightCorner = buildCircleVerticesIndices trCenter trRadius color

            let blRadius = rectData.CornerRadius.BottomLeft
            let blCenter = vec (box.X + blRadius) (box.Y + box.Height - blRadius)
            let bottomLeftCorner = buildCircleVerticesIndices blCenter blRadius color

            let brRadius = rectData.CornerRadius.BottomLeft
            let brCenter = vec (box.X + box.Width - brRadius) (box.Y + box.Height - blRadius)
            let bottomRightCorner = buildCircleVerticesIndices brCenter brRadius color

            // draw edge rectangles
            let topRectHeight = max tlRadius trRadius
            let topRectBox = buildBox (box.X + tlRadius) box.Y (box.Width - tlRadius - trRadius) topRectHeight
            let topRect = buildRectVerticesIndices topRectBox color

            let bottomRectHeight = max blRadius brRadius
            let bottomRectBox = buildBox (box.X + blRadius) (box.Y + box.Height - bottomRectHeight) (box.Width - blRadius - brRadius) bottomRectHeight
            let bottomRect = buildRectVerticesIndices bottomRectBox color

            let leftRectWidth = max tlRadius blRadius
            let leftRectBox = buildBox box.X (box.Y + tlRadius) leftRectWidth (box.Height - tlRadius - blRadius)
            let leftRect = buildRectVerticesIndices leftRectBox color

            let rightRectWidth = max trRadius brRadius
            let rightRectBox = buildBox (box.X + box.Width - rightRectWidth) (box.Y + trRadius) rightRectWidth (box.Height - trRadius - brRadius)
            let rightRect = buildRectVerticesIndices rightRectBox color

            // draw center
            let centerBox = buildBox tlCenter.X tlCenter.Y (box.Width - leftRectWidth - rightRectWidth) (box.Height - topRectHeight - bottomRectHeight)
            let centerRect = buildRectVerticesIndices centerBox color

            let add (v,i) state =
                state
                |> addVertices "blank" v i

            state
            |> add topLeftCorner
            |> add topRightCorner
            |> add bottomLeftCorner
            |> add bottomRightCorner
            |> add topRect
            |> add bottomRect
            |> add leftRect
            |> add rightRect
            |> add centerRect
    
    let drawText context state box data =
        let spriteBatch = context.SpriteBatch
        let graphicsDevice = spriteBatch.GraphicsDevice

        let maybeFont = 
            context.Fonts
            |> Map.tryFind data.FontId
        
        match maybeFont with
        | Some font ->
            let textureKey = sprintf "gen_txt_%f_%f_%s" box.X box.Y data.Text
            let size = font.MeasureString (data.Text)
            let renderTarget = new RenderTarget2D(graphicsDevice, int size.X, int size.Y)
            graphicsDevice.SetRenderTarget(renderTarget)
            graphicsDevice.Clear Color.Transparent
            spriteBatch.Begin(
                rasterizerState = new RasterizerState ( MultiSampleAntiAlias = false )
            )
            spriteBatch.DrawString(font, data.Text, new Vector2(0f, 0f), Color.White)
            spriteBatch.End()
            spriteBatch.GraphicsDevice.SetRenderTarget(null)

            //use measured text width and height to avoid any scaling strangeness
            let fontBox = buildBox box.X box.Y size.X size.Y

            let vertices, indices = buildRectVerticesIndices fontBox data.TextColor

            state
            |> addTexture true textureKey renderTarget
            |> addVertices textureKey vertices indices

        | None -> state

    let renderCommand (context: MonogameRendererContext) state cmd =
        let box = cmd.BoundingBox

        match cmd.RenderType with
        | Rectangle data ->
            drawRectangle state box data
        | Border borderData ->
            state
        | Text data ->
            drawText context state box data
        | Image img ->
            state
        | CustomDisplay data ->
            data.Handler box
            state
        | ScissorStart ->
            let rect = boxToRec box
            state
            |> newBatch
            |> startClip rect
        | ScissorEnd ->
            state
            |> newBatch
            |> endClip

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

        let result = 
            cmds
            |> List.fold (renderCommand context) state
            |> renderVertices context
        
        result.GeneratedTextures
        |> List.choose (fun key ->
            result.Textures
            |> Map.tryFind key
        )
        |> List.iter (fun texture -> texture.Dispose())

        ()