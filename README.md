# Flax

An F# layout library based heavily on [Clay](https://www.nicbarker.com/clay). Built because I found myself working on a project in Monogame and lamenting the lack of HTML and CSS. Flax allows for a responsive layout that mimics how the browser does it, without requiring a browser. The elements are created using a (computation expression)[https://learn.microsoft.com/en-us/dotnet/fsharp/language-reference/computation-expressions] to support a syntax that mimcs html.

## How to Use

Here is a renderer agnostic example on how to use Flax. For some renderer specific examples look in the Renderers folder and the test projects in there.

```fsharp
open Flax.Models
open Flax.ColorModule
open Flax.Renderers.Raylib
open Flax.Helpers
open Flax.Attributes.Models
open Flax.Attributes.Setup
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement

// define a set of flax elements, probably will take a state model in a real program
let buildFlax () =
    // create a container element with a name, a list of attributes, and child elements
    flax "background" [
        //attributes are from the Flax.Attributes.Setup module and access by attrs
        attrs.backgroundColor Colors.Gray
        attrs.pad {
            All 10us
        }
        attrs.gap 10us
    ] {
        //each level of element is defined the same way
        flax "blue" [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.pad {
                All 10us
            }
            attrs.gap 5us
            attrs.size { 
                Width (fixedSize 200f)
                Height (fixedSize 200f)
            }
            attrs.alignY CenterY
            attrs.alignX Right
        ] {
            //use flaxText to put text on the screen, it takes a list of text attributes and the text to display
            flaxText [
                //text attributes are accessed by txt instead of attrs
                txt.fontColor Colors.White
            ] "Here is some text in a fixed sized box! lots of text, lots of text, lots of text"
            flaxText [
                txt.fontColor Colors.White
            ] "more text more text, here is a bunch more text"
            flax "red" [
                attrs.backgroundColor Colors.Red;
                attrs.size { 
                    Width (fixedSize 20f)
                    Height (fixedSize 20f)
                }
            ]
        }
    }

// the element context holds the state needed to generate render commands from an element tree
let setupElementContext width height =

    //build the initial pointerState by passing in None for the previous state
    //buildPointerState gets the mouse information from the renderer
    let initialPointerState = buildPointerState None

    let measureFont = (fun fontId s -> 
        //get font using font Id, this is not included in Flax
        let font = getFont fontId
        //measuring the text will be renderer specific
        let dim = renderer.MeasureText font
        //convert the renderer dims to Flax dims
        fontDim dim.X dim.Y
    )
    let ec = elementContext width height measureFont initialPointerState

    ec

// the elements get build by an element context at a particular coordinate
// if debug is activated a sidebar will be added with information about the elements
let getRenderCommands elementContext x y showDebug elements =
    elements
    |> build elementContext (x, y) showDebug


//main loop
[<EntryPoint>]
let main args =
    let width = 1000f
    let height = 800f

    //can activate a debug sidebar that shows a list of the elements
    let showDebugSidebar = false

    let ec = setupElementContext width height
    //the loop will be renderer specific
    while rendererLoop() do
        //get current screenWidth and screenHeight from renderer (or leave it set to particular dimensions if only doing part of the screen)
        ec.SetDimensions screenWidth screenHeight

        //update the pointer information from the previous state
        currentPointerState <- buildPointerState (Some currentPointerState)
        ec.SetPointerState currentPointerState

        //get the mouse info and the time info and use it to update the scroll
        ec.UpdateMouseScroll mouseWheelDelta deltaTime

        //get the render the commands with the update elementContext
        buildFlax ()
        |> getRenderCommands ec (0f, 0f) showDebugSidebar
        |> renderFlax // renderFlax will need to be setup for any particular renderer
    0
```

In raylib the above flax will render as:
![Raylib Flax Example](./Screenshot_Raylib.png)

The steps are

1. Initalize the element context
2. In the loop:
    1. Update Dimensions
    2. Update pointer state
    3. Update scroll state
    4. Create Elements
    5. Build Elements
    6. Render the Elements

## Debug Tools

Flax includes built-in debugging sidebar to allow for checking the elements in the UI. It can be enabled when building the elements. The debug sidebar allows for each elements data to be inspected and also includes a list of any warnings or errors for the elements.

![Raylib Debug Example](./Screenshot_Raylib_Debug.png)

## Renderers

There are two renderers already build, one for Raylib and one for Brutal (which uses openGL). These can be found in the Renderers folder. Any custom renderer will need to be able to take a list of RenderCommands that are output by `getRenderCommands` and draw them to the screen. As part of that, there will need to be a way to map fontIds and imageIds to actual fonts and textures and a way to measure text.

* [Brutal](Renderers/Flax.Renderers.Brutal/BrutalRenderer.fs)
* [Raylib](Renderers/Flax.Renderers.Raylib/RaylibRenderer.fs)
* [Monogame](Renderers/Flax.Renderers.Monogame/MonogameRenderer.fs)

## Examples

There are several examples and a shared example base in the Examples folder. An example for the Brutal renderer, an example for the Raylib renderer, a raylib example with Linen, and a monogame example with Linen.

* [Brutal](Examples/Brutal.Renderer/Program.fs)
* [Raylib](Examples/Raylib.Renderer/Program.fs)
* [Raylib.Linen](Examples/Raylib.Linen/Program.fs)
* [Monogame.Linen](Examples/Monogame.Linen/Program.fs)

# Linen

Linen combines flax with Elmish to encapsulate Flax with a Model View Update loop. Flax was built with that sort of loop in mind.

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

# Credits / Projects to Check Out

This wouldn't exist without [Xelmish](https://github.com/ChrisPritchard/Xelmish), which sets the foundation for what this project does. I have been using it for a while and wanted a layout engine like clay because of my work with Xelmish.