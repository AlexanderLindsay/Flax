namespace Flax.Renderers.Monogame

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
        DefaultRasterizerState: RasterizerState
        TextRasterizerState: RasterizerState
        VertexEffect: BasicEffect
    }

type Batch
    = VertexBatch of VertexBatch
    | ClipStart of Rectangle
    | ClipEnd
    | TextBatch of TextBatch
and VertexBatch =
    {
        TextureKey: string
        Vertices: VertexPositionColorTexture list
        Indices: int list
    }
and TextBatch =
    {
        Font: SpriteFont
        Text: string
        Position: System.Numerics.Vector2
        Color: Color
    }

type RenderInfo =
    {
        Textures: Map<string, Texture2D>
        Transformation: Matrix
        Batches: Batch list
        CurrentBatch: VertexBatch
    }

module Renderer =

    let setupRasterizers () =
        let defaultRasterizerState = new RasterizerState (ScissorTestEnable = true, CullMode = CullMode.None)
        let textRasterizerState = new RasterizerState (MultiSampleAntiAlias = false, ScissorTestEnable = true, CullMode = CullMode.None)

        defaultRasterizerState, textRasterizerState
    
    let setupVertexEffect graphicsDevice =
        let basicEffect = new BasicEffect(graphicsDevice)
        basicEffect.VertexColorEnabled <- true
        basicEffect.LightingEnabled <- false
        basicEffect.TextureEnabled <- true
        basicEffect.FogEnabled <- false
        basicEffect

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
    
    let textBatch font text position color state =
        let batch = 
            {
                Font = font
                Text = text
                Position = position
                Color = color
            }
            |> TextBatch
        { state with Batches = state.Batches @ [batch]}
    
    let addTexture textureKey texture state =
        let alreadyAdded = 
            state.Textures
            |> Map.containsKey textureKey
        match alreadyAdded with
        | true -> state
        | false ->
            let textures =
                state.Textures
                |> Map.add textureKey texture
            { state with 
                Textures = textures 
            }
    let addVertices textureKey (vertices: VertexPositionColorTexture list) (relativeIndices: int list) state =
        match state.CurrentBatch.TextureKey = textureKey with
        | true ->
            state
            |> addToCurrentBatch state.Transformation vertices relativeIndices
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

    let renderVertexBatch (basicEffect: BasicEffect) (graphicsDevice: GraphicsDevice) missingTexture textures batch =
        let indicesCount = batch.Indices.Length
        let texture =
            textures
            |> Map.tryFind batch.TextureKey
            |> Option.defaultValue missingTexture

        match indicesCount with
        | ic when ic > 0 ->
            basicEffect.Texture <- texture

            basicEffect.CurrentTechnique.Passes[0].Apply()

            let vertexBuffer = new VertexBuffer(graphicsDevice, VertexPositionColorTexture.VertexDeclaration, batch.Vertices.Length, BufferUsage.WriteOnly);
            vertexBuffer.SetData(
                batch.Vertices
                |> List.toArray
            )
            graphicsDevice.SetVertexBuffer(vertexBuffer)

            let indexBuffer = new IndexBuffer(graphicsDevice, IndexElementSize.ThirtyTwoBits, batch.Indices.Length, BufferUsage.WriteOnly)
            indexBuffer.SetData (
                batch.Indices
                |> List.toArray
            )
            graphicsDevice.Indices <- indexBuffer

            let count = indicesCount / 3 // 3 indices per triangle
            graphicsDevice.DrawIndexedPrimitives(PrimitiveType.TriangleList, 0, 0, count)

            vertexBuffer.Dispose()
            indexBuffer.Dispose()
        | _ -> ()
    
    let renderBatch (context: MonogameRendererContext) textures clipRectStack batch =
        let spriteBatch = context.SpriteBatch
        let missingTexture = context.MissingTexture

        let graphicsDevice = spriteBatch.GraphicsDevice

        match batch with
        | ClipStart rect ->
            let prior = graphicsDevice.ScissorRectangle
            graphicsDevice.ScissorRectangle <- rect
            prior :: clipRectStack
        | ClipEnd ->
            match clipRectStack with
            | prior :: rest ->
                graphicsDevice.ScissorRectangle <- prior
                rest
            | _ ->
                let defaultRect = new Rectangle (0, 0, graphicsDevice.Viewport.Width, graphicsDevice.Viewport.Height)
                graphicsDevice.ScissorRectangle <- defaultRect
                clipRectStack
        | VertexBatch vb ->
            renderVertexBatch context.VertexEffect graphicsDevice missingTexture textures vb
            clipRectStack
        | TextBatch tb ->
            spriteBatch.Begin(
                rasterizerState = context.TextRasterizerState
            )
            spriteBatch.DrawString(tb.Font, tb.Text,tb.Position, tb.Color)
            spriteBatch.End()
            clipRectStack
        
    let renderVertices (context: MonogameRendererContext) state =
        let state' = 
            state
            |> newBatch
        
        state'
        |> getBatches
        |> List.fold (renderBatch context state.Textures) []
        |> ignore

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
    
    let buildCircumferenceSectionVertices (center: System.Numerics.Vector2) radius startAngle endAngle segments color =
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

        circlePoints
        |> List.map (fun (x,y) ->
            let u = 0.5f + (x - center.X) / size
            let v = 0.5f + (y - center.Y) / size
            new VertexPositionColorTexture(
                vec3 x y 0f,
                (mgColor >> packColor) color, 
                vec u v)
        )
    
    let buildRingSectionVerticesIndices (center: System.Numerics.Vector2) innerRadius outerRadius startAngle endAngle segments color =
        let stepLength = (endAngle - startAngle) / (float32 segments)

        let ringPoints =
            seq {
                for i in 0 .. segments do
                    let angle = float32 i * stepLength

                    let ix1 =
                        angle
                        |> System.Single.DegreesToRadians 
                        |> cos
                        |> multi innerRadius
                    let iy1 =
                        angle
                        |> System.Single.DegreesToRadians 
                        |> sin
                        |> multi innerRadius

                    let ix2 =
                        angle + stepLength
                        |> System.Single.DegreesToRadians 
                        |> cos
                        |> multi innerRadius
                    let iy2 =
                        angle + stepLength
                        |> System.Single.DegreesToRadians 
                        |> sin
                        |> multi innerRadius

                    let ox1 =
                        angle
                        |> System.Single.DegreesToRadians 
                        |> cos
                        |> multi outerRadius
                    let oy1 =
                        angle
                        |> System.Single.DegreesToRadians 
                        |> sin
                        |> multi outerRadius

                    let ox2 =
                        angle + stepLength
                        |> System.Single.DegreesToRadians 
                        |> cos
                        |> multi outerRadius
                    let oy2 =
                        angle + stepLength
                        |> System.Single.DegreesToRadians 
                        |> sin
                        |> multi outerRadius

                    yield (ix1, iy1)
                    yield (ix2, iy2)
                    yield (ox1, oy1)
                    yield (ox2, oy2)
            }
            |> Seq.map (fun (x,y) ->
                (center.X + x, center.Y + y)
            )
            |> Seq.toList
        
        let verts = 
            ringPoints
            |> List.map (fun (x,y) ->
                new VertexPositionColorTexture(
                    vec3 x y 0f,
                    (mgColor >> packColor) color, 
                    vec 0f 0f)
            )
        
        let indices =
            seq {
                for i in 0 .. segments do
                    let offset = i * 4
                    (*
                        0: inner 1
                        1: inner 2
                        2: outer 1
                        3: outer 2

                        triangle 1: i1 - i2 - o1 / 0 1 2
                        triangle 2: i2 - o2 - o1 / 1 3 2
                    *)
                    yield offset
                    yield offset + 1
                    yield offset + 2

                    yield offset + 1
                    yield offset + 3
                    yield offset + 2
            }
            |> Seq.toList
        
        verts, indices

    let buildCircleVerticesIndices (center: System.Numerics.Vector2) radius color =
        let startAngle = 0f
        let endAngle = 360f
        let segments = 16

        let circumference =
            buildCircumferenceSectionVertices center radius startAngle endAngle segments color
        
        let cU = 0.5f
        let cV = 0.5f
        let centerVert =
            new VertexPositionColorTexture(
                vec3 center.X center.Y 0f,
                (mgColor >> packColor) color, 
                vec cU cV)
        
        let vertices =
            [
                centerVert
            ] @ circumference
        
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

    type Horizontal
        = Left
        | Right
    
    type Vertical
        = Top
        | Bottom

    let buildRoundedCorner box radius color vertical horizontal =
        match radius <= 0f with
        | true -> [], []
        | false ->
            let cx =
                match horizontal with
                | Left -> box.X + radius
                | Right -> box.X + box.Width - radius
            
            let cy =
                match vertical with
                | Top -> box.Y + radius
                | Bottom -> box.Y + box.Height - radius

            let center = vec cx cy
            buildCircleVerticesIndices center radius color
    
    let addRoundedRectVerticesIndices (box: Models.BoundingBox) (radii: Attributes.Models.CornerRadius) color textureKey  state =

        let add s (v, i) =
            s
            |> addVertices textureKey v i

        seq {
            // draw circles in corners
            let tlRadius = radii.TopLeft
            yield buildRoundedCorner box tlRadius color Top Left

            let trRadius = radii.TopRight
            yield buildRoundedCorner box trRadius color Top Right

            let blRadius = radii.BottomLeft
            yield buildRoundedCorner box blRadius color Bottom Left

            let brRadius = radii.BottomLeft
            yield buildRoundedCorner box brRadius color Bottom Right 

            // draw edge rectangles
            let topRectHeight = max tlRadius trRadius
            let bottomRectHeight = max blRadius brRadius
            let leftRectWidth = max tlRadius blRadius
            let rightRectWidth = max trRadius brRadius

            let topRectBox = buildBox (box.X + tlRadius) box.Y (box.Width - tlRadius - trRadius) topRectHeight
            yield buildRectVerticesIndices topRectBox color

            let bottomRectBox = buildBox (box.X + blRadius) (box.Y + box.Height - bottomRectHeight) (box.Width - blRadius - brRadius) bottomRectHeight
            yield buildRectVerticesIndices bottomRectBox color

            let leftRectBox = buildBox box.X (box.Y + tlRadius) leftRectWidth (box.Height - tlRadius - blRadius)
            yield buildRectVerticesIndices leftRectBox color

            let rightRectBox = buildBox (box.X + box.Width - rightRectWidth) (box.Y + trRadius) rightRectWidth (box.Height - trRadius - brRadius)
            yield buildRectVerticesIndices rightRectBox color

            // draw center
            let centerTopLeftX = box.X + tlRadius
            let centerTopLeftY = box.Y + tlRadius
            let centerBox = buildBox centerTopLeftX centerTopLeftY (box.Width - leftRectWidth - rightRectWidth) (box.Height - topRectHeight - bottomRectHeight)
            yield buildRectVerticesIndices centerBox color
        }
        |> Seq.fold add state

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
            state
            |> addRoundedRectVerticesIndices box rectData.CornerRadius color "blank"
    
    let drawBorder state box data =
        let border = data.Borders
        let corners = data.CornerRadius
        let color = border.BorderColor

        let left = border.LeftBorder |> float32
        let right = border.RightBorder |> float32
        let top = border.TopBorder |> float32
        let bottom = border.BottomBorder |> float32

        match color = ColorModule.Colors.Transparent with
        | true -> state // don't draw borders if transparent
        | false ->
            let add s (v,i) =
                s
                |> addVertices "blank" v i

            let vertInds = 
                seq {
                    if left > 0f then
                        yield buildRectVerticesIndices (buildBox box.X (box.Y + corners.TopLeft) left (box.Height - corners.TopLeft - corners.BottomLeft)) color
                    if right > 0f then
                        yield buildRectVerticesIndices (buildBox (box.X + box.Width - right) (box.Y + corners.TopRight) right (box.Height - corners.TopRight - corners.BottomRight)) color
                    if top > 0f then
                        yield buildRectVerticesIndices (buildBox (box.X + corners.TopLeft) box.Y (box.Width - corners.TopLeft - corners.TopRight) top) color
                    if bottom > 0f then
                        yield buildRectVerticesIndices (buildBox (box.X + corners.BottomLeft) (box.Y + box.Height - bottom) (box.Width - corners.BottomLeft - corners.BottomRight) bottom) color
                    if corners.TopLeft > 0f then
                        yield buildRingSectionVerticesIndices (vec (box.X + corners.TopLeft) (box.Y + corners.TopLeft)) 
                            (corners.TopLeft - (float32 top)) corners.TopLeft
                            180f 270f 10 color
                    if corners.TopRight > 0f then
                        yield buildRingSectionVerticesIndices (vec (box.X + box.Width - corners.TopRight) (box.Y + corners.TopRight)) 
                            (corners.TopRight - (float32 top)) corners.TopRight
                            270f 360f 10 color
                    if corners.BottomLeft > 0f then
                        yield buildRingSectionVerticesIndices (vec (box.X + corners.BottomLeft) (box.Y + box.Height - corners.BottomLeft)) 
                            (corners.BottomLeft - (float32 bottom)) corners.BottomLeft
                            90f 180f 10 color
                    if corners.BottomRight > 0f then
                        yield buildRingSectionVerticesIndices (vec (box.X + box.Width - corners.BottomRight) (box.Y + box.Height - corners.BottomLeft)) 
                            (corners.BottomRight - (float32 bottom)) corners.BottomRight
                            0f 90f 10 color
                }
            
            vertInds
            |> Seq.fold add state
    
    let drawImage context state box data =
        let color = 
            data.ImageTint
            |> Option.defaultValue ColorModule.Colors.White

        let image =
            context.Images
            |> Map.tryFind data.ImageId
            |> Option.defaultValue context.MissingTexture

        let vertices, indices = buildRectVerticesIndices box color
        
        state
        |> addTexture data.ImageId image
        |> addVertices data.ImageId vertices indices

    let drawText context state box data =
        let maybeFont = 
            context.Fonts
            |> Map.tryFind data.FontId
        
        match maybeFont with
        | Some font ->
            let position = vec box.X box.Y
            state
            |> newBatch
            |> textBatch font data.Text position (mgColor data.TextColor)

        | None -> state

    let renderCommand (context: MonogameRendererContext) state cmd =
        let box = cmd.BoundingBox

        match cmd.RenderType with
        | Rectangle data ->
            drawRectangle state box data
        | Border data ->
            drawBorder state box data
        | Text data ->
            drawText context state box data
        | Image img ->
            drawImage context state box img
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

        context.SpriteBatch.GraphicsDevice.RasterizerState <- context.DefaultRasterizerState

        let state =
            {
                Transformation = transformation
                Textures = 
                    Map.empty
                    |> Map.add "blank" context.BlankTexture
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
        |> ignore
        
        ()