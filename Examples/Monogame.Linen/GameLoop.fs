namespace Monogame.Linen

open Microsoft.Xna.Framework
open Microsoft.Xna.Framework.Input
open Microsoft.Xna.Framework.Graphics

open Models
open Funcs

module GameLoop =

    type GameLoop<'d> (config: GameLoopConfig, initialMouseState: MouseState) as this =
        inherit Game ()

        let graphics = new GraphicsDeviceManager (this)

        let mutable spriteBatch = Unchecked.defaultof<_>
        let mutable assets = 
            {
                MissingTexture = Unchecked.defaultof<_>
                BlankTexture = Unchecked.defaultof<_>
                Fonts = Map.empty
                Images = Map.empty
            }

        let mutable linenState = None

        let mutable previousMouseState = initialMouseState

        do
            graphics.PreferredBackBufferWidth <- config.Width
            graphics.PreferredBackBufferHeight <- config.Height
            graphics.ApplyChanges ()
            graphics.PreferredBackBufferWidth <- config.Width
            graphics.PreferredBackBufferHeight <- config.Height
            graphics.ApplyChanges ()

            this.IsMouseVisible <- true

            graphics.SynchronizeWithVerticalRetrace <- true
        
        member __.SetLinen<'d> (linen: Linen.LinenState<MonogameRendererContext, 'd>) =
            linenState <- Some linen
        
        member __.MeasureFont (fontId, (text: string)) =
            assets.Fonts
            |> Map.tryFind fontId
            |> Option.map (fun font ->
                let size = font.MeasureString(text)
                size.X, size.Y
            )
            |> Option.defaultValue (0f, 0f)
        
        override __.LoadContent () =
            spriteBatch <- new SpriteBatch (graphics.GraphicsDevice)

            this.Content.RootDirectory <- "Content"

            let defaultImage = this.Content.Load<Texture2D>("images/purple checkers board")
            let bird = this.Content.Load<Texture2D>("images/bird")

            let atkinson = this.Content.Load<SpriteFont>("fonts/AtkinsonHyperlegible")

            let blankTexture = new Texture2D (graphics.GraphicsDevice, 1, 1)
            blankTexture.SetData<Color> [| Color.White |]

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
                }
            assets <- loadedAssets
            ()
        
        override __.UnloadContent (): unit = 
            base.UnloadContent()
            assets.BlankTexture.Dispose()
        
        override __.Update gameTime =
            let deltaTime = gameTime.ElapsedGameTime.TotalSeconds |> float32

            match linenState with
            | None -> failwith "Game Loop must be setup with Linen"
            | Some linen ->
                let currentMouse, pointer, scroll = buildMouse previousMouseState deltaTime
                Linen.Funcs.linenUpdate linen pointer scroll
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
                }

            match linenState with
            | None -> failwith "Game Loop must be setup with Linen"
            | Some linen ->
                Linen.Funcs.linenDraw renderContext linen