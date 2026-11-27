namespace Monogame.Linen

open Microsoft.Xna.Framework
open Microsoft.Xna.Framework.Graphics

open Models
open Funcs

module GameLoop =

    type GameLoop<'d> (config: GameLoopConfig, initialInputs: Inputs) as this =
        inherit Game ()

        let graphics = new GraphicsDeviceManager (this)

        let mutable spriteBatch = Unchecked.defaultof<_>
        let mutable assets = 
            {
                MissingTexture = Unchecked.defaultof<_>
                BlankTexture = Unchecked.defaultof<_>
                Fonts = Map.empty
                Images = Map.empty
                DefaultRasterizerState = Unchecked.defaultof<_>
                TextRasterizerState = Unchecked.defaultof<_>
                ScissorRasterizerState = Unchecked.defaultof<_>
                VertexEffect = Unchecked.defaultof<_>
            }

        let mutable linenState = None

        let mutable inputs = 
            initialInputs

        member __.SetLinen<'d> (linen: Linen.LinenState<MonogameRendererContext, 'd, Inputs>) =
            linenState <- Some linen
        
        member __.MeasureFont (fontId, (text: string)) =
            assets.Fonts
            |> Map.tryFind fontId
            |> Option.map (fun font ->
                let size = font.MeasureString(text)
                size.X, size.Y
            )
            |> Option.defaultValue (0f, 0f)
        
        override __.Initialize (): unit = 
            this.Window.Title <- config.Title

            graphics.IsFullScreen <- false
            graphics.PreferredBackBufferWidth <- config.Width
            graphics.PreferredBackBufferHeight <- config.Height
            graphics.SynchronizeWithVerticalRetrace <- true
            graphics.ApplyChanges ()

            this.IsMouseVisible <- true

            base.Initialize()

        override __.LoadContent () =
            spriteBatch <- new SpriteBatch (graphics.GraphicsDevice)

            this.Content.RootDirectory <- "Content"

            let defaultImage = this.Content.Load<Texture2D>("images/purple checkers board")
            let bird = this.Content.Load<Texture2D>("images/bird")

            let atkinson = this.Content.Load<SpriteFont>("fonts/AtkinsonHyperlegible")

            let blankTexture = new Texture2D (graphics.GraphicsDevice, 1, 1)
            blankTexture.SetData<Color> [| Color.White |]

            let defaultRasterizerState, textRasterizerState, scissorRasterizerState 
                = Renderer.setupRasterizers ()
            
            let vertexEffect = Renderer.setupVertexEffect graphics.GraphicsDevice

            let loadedAssets =
                {
                    MissingTexture = defaultImage
                    BlankTexture = blankTexture
                    Fonts = 
                        Map.empty
                        |> Map.add "default" atkinson
                    Images =
                        Map.empty
                        |> Map.add "default" defaultImage
                        |> Map.add "bird" bird
                    DefaultRasterizerState = defaultRasterizerState
                    TextRasterizerState = textRasterizerState
                    ScissorRasterizerState = scissorRasterizerState
                    VertexEffect = vertexEffect
                }
            assets <- loadedAssets
            ()
        
        override __.UnloadContent (): unit = 
            base.UnloadContent()
            assets.BlankTexture.Dispose()
            assets.DefaultRasterizerState.Dispose()
            assets.TextRasterizerState.Dispose()
            assets.ScissorRasterizerState.Dispose()
            assets.VertexEffect.Dispose()
        
        override __.Update gameTime =
            let deltaTime = gameTime.ElapsedGameTime.TotalSeconds |> float32

            inputs <- buildInputs (Some inputs)

            match linenState with
            | None -> failwith "Game Loop must be setup with Linen"
            | Some linen ->
                let pointer, scroll = buildMouse inputs deltaTime
                Linen.Funcs.linenUpdate linen pointer scroll inputs
            ()
        
        override __.Draw gameTime =
            let graphicsDevice = this.GraphicsDevice

            graphicsDevice.Clear Color.Black

            let renderContext =
                {
                    MissingTexture = assets.MissingTexture
                    BlankTexture = assets.BlankTexture
                    SpriteBatch = spriteBatch
                    Fonts = assets.Fonts
                    Images = assets.Images
                    DefaultRasterizerState = assets.DefaultRasterizerState
                    TextRasterizerState = assets.TextRasterizerState
                    ScissorRasterizerState = assets.ScissorRasterizerState
                    VertexEffect = assets.VertexEffect
                }

            match linenState with
            | None -> failwith "Game Loop must be setup with Linen"
            | Some linen ->
                Linen.Funcs.linenDraw renderContext linen