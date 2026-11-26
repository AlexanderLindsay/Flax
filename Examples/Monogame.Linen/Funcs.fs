namespace Monogame.Linen

open Microsoft.Xna.Framework.Input
open Flax.Helpers
open Flax.ElementContextModels
open Linen.Models

open Models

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
    
    let buildMouse inputs time =
        let position = buildMousePosition inputs.MouseState
        let scroll = buildMouseScroll inputs.MouseState inputs.LastMouseState time

        position, scroll
    
    let buildInputs previous =
        let mouse = Mouse.GetState()
        let keyboard = Keyboard.GetState()

        match previous with
        | None ->

            {
                LastKeyboardState = keyboard
                KeyboardState = keyboard
                LastMouseState = mouse
                MouseState = mouse
            }
        | Some prior ->
            { 
                LastKeyboardState = prior.KeyboardState
                KeyboardState = keyboard
                LastMouseState = prior.LastMouseState
                MouseState = mouse
            }