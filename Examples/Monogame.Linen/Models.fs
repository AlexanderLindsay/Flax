namespace Monogame.Linen

open Microsoft.Xna.Framework.Graphics
open Microsoft.Xna.Framework.Input

module Models =

    type GameLoopConfig =
        {
            Title: string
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
            DefaultRasterizerState: RasterizerState
            TextRasterizerState: RasterizerState
            ScissorRasterizerState: RasterizerState
            VertexEffect: BasicEffect
        }
    
    type Inputs =
        {
            LastKeyboardState: KeyboardState
            KeyboardState: KeyboardState
            LastMouseState: MouseState
            MouseState: MouseState
        }