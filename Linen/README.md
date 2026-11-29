# Linen

Linen combines flax with Elmish to encapsulate Flax with a Model View Update loop. Flax was built with that sort of loop in mind.

## Setup

Setting up Linen involves creating the Elmish program (with the three functions: init, update, view), calling the Linen weave function with that program, and then calling the Linen update and draw functions in the application loop. The view function should return a LinenView object which will hold the flax info and a list of other LinenItems (listeners or custom draw items)

```fsharp
    //pseudo code for how to setup and use Linen (see Monogame.Linen or Raylib.Linen for working examples)
    let width = 1000 // width of the window (or the flax subsection of the window)
    let height = 800 //height of the window (or the flax subsection of the window)
    let init () =
        //init the model
    let update msg model =
        //handle messages and update the model
    let view model dispatch =
        //build the flax element tree and collect listeners or custom draw items
        {
            Flax = {
                FlaxNode = Some flaxNode; // the root of the flax element tree
                IsDebug = false //if the flax debug sidebar should be shone
                Coor = None; //if the flax is positioned not at 0,0
            }
            Items = []
        }
    let loop linen =
        //the actual loop might need to have an exit condition like Raylib.WindowShouldClose
        while true do
            let mouse = getCurrentMouseState () // get the mouse position and button states
            let scroll = getScrollState () // get the mouse scroll wheel state
            linenUpdate linen mouse scroll ()

            BeginDrawing () // if the renderer requires a begin
            ClearBackground () // renderer specific clear command

            let customData = None //the renderer might need data passed into it
            linenDraw customData linen

            EndDrawing () // if the renderer requires an end
    let onExit () =
        //any cleanup
    let pointerState = getCurrentMouseState () // get the mouse position and button states
    let measureFont fontId text =
        // get renderer specific font with the fontId
        // measure the size of the text using that font
        // return the fontDim
    let data = ... // this data gets passed to custom draws
    
    //setup the Elmish program and pass it to the Linen weave function
    let program = Program.mkProgram init update view
    let linen = 
        program
        |> Program.withTermination (function | Quit -> true | _ -> false) onExit //assumes that one of the message types is Quit
        |> weave width height pointerState measureFont renderer data //builds Linen

    //pass linen to the game loop
    loop linen
```