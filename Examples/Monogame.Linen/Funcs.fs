namespace Monogame.Linen

open Microsoft.Xna.Framework.Input
open Flax.Helpers
open Flax.ElementContextModels
open Linen.Models

module Funcs =

    let convertButtonState = 
        function
        | ButtonState.Pressed -> CurrentlyPressed
        | ButtonState.Released -> CurrentlyReleased
        | _ -> CurrentlyReleased

    let buildMousePosition (mouse: MouseState) =
        {
            Position = vec (float32 mouse.X) (float32 mouse.Y);
            LeftButtonState = convertButtonState mouse.LeftButton;
            RightButtonState = convertButtonState mouse.RightButton;
        }
    
    let buildMouseScroll (current: MouseState) (previous: MouseState) time =
        let x = current.HorizontalScrollWheelValue - previous.HorizontalScrollWheelValue
        let y = current.ScrollWheelValue - previous.ScrollWheelValue

        {
            WheelDelta = vec (float32 x) (float32 y)
            TimeDelta = time
        }
    
    let buildMouse previous time =
        let mouse = Mouse.GetState()

        let position = buildMousePosition mouse
        let scroll = buildMouseScroll mouse previous time

        mouse, position, scroll