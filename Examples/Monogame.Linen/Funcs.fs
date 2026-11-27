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
        //scale is just by feel, might need a better way to do this
        let scale v = 
            float32 v * 0.05f

        let x = 
            current.HorizontalScrollWheelValue - previous.HorizontalScrollWheelValue
            |> scale

        let y = 
            current.ScrollWheelValue - previous.ScrollWheelValue
            |> scale

        {
            WheelDelta = vec x y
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
                LastMouseState = prior.MouseState
                MouseState = mouse
            }