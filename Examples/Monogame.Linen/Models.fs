namespace Monogame.Linen

open Microsoft.Xna.Framework.Graphics

module Models =

    type GameLoopConfig =
        {
            Width: int
            Height: int
        }
    
    type Model =
        {
            DebugFlax: bool
            Name: string
        }
    
    type Message
        = ToggleDebug
        | Quit
    
    type Assets =
        {
            MissingTexture: Texture2D
            BlankTexture: Texture2D
            Images: Map<string, Texture2D>
            Fonts: Map<string, SpriteFont>
        }