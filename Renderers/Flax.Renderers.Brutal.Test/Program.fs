namespace Flax.Renderers.Brutal.Test

open System
open Brutal
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Brutal.SdlApi.Ttf
open Flax.Renderers.Brutal.Models
open Flax.Renderers.Brutal.Wrappers
open Flax.Renderers.Brutal.Renderer
open Flax.Renderers.Brutal.Text
open Flax.Helpers
open Flax.FontMeasurement
open Flax.ElementContext
open Flax.ElementContextModels
open Flax.ElementBuilder
open Flax.Renderers.Test.Base

module BrutalTest =

    let initProgram () =
        SdlTtf.Init()

        let wasAlreadyInit = Glfw.Init ()
        match wasAlreadyInit with
        | true -> ()
        | false ->
            let code,message = Glfw.GetError()
            raise <| new InvalidOperationException(sprintf "Failed to initialize GLFW: %A, %s" code message)

    let run () =
        let width = 1200
        let height = 600

        Glfw.WindowHint(GlfwWindowHint.ContextVersionMajor, 4)
        Glfw.WindowHint(GlfwWindowHint.ContextVersionMinor, 1)
        Glfw.WindowHint(GlfwWindowHint.OpenGlProfile, Glfw.Constants.GLFW_OPENGL_CORE_PROFILE)

        if Platform.IsMacOS then Glfw.WindowHint(GlfwWindowHint.Resizable, Glfw.Constants.GLFW_FALSE)

        let mutable windowInfo = 
            GlfwWindow.CreateInfo (Title = "Hello World", Size = new int2 (width, height), Monitor = GlfwMonitor.Null, Share = null)
        use window = Glfw.CreateWindow (&windowInfo)

        window.MakeContextCurrent()
        Glfw.SwapInterval(1)

        if not (Glad.Initialize (GlGetProcAddressFunc Glfw.PInvoke.GetProcAddress)) then raise <| InvalidOperationException("Failed to initialize OpenGL")

        let mutable keys = Map.empty
        window.add_OnKey (GlfwKeyCallback (fun handle key _ action _ ->
            keys
            |> Map.add key action
            |> (fun m ->
                keys <- m
            )
            if key = GlfwKey.Escape then handle.ShouldClose <- true
        ))

        let mutable scrollDelta = vec 0f 0f
        window.add_OnScroll (GlfwScrollCallback (fun handle value ->
            scrollDelta <- vec (float32 value.X) (float32 value.Y)
        ))

        OpenGl.Viewport(0, 0, width, height)
        OpenGl.Enable(GlCapability.Blend)
        OpenGl.BlendFunc(OpenGl.GL_SRC_ALPHA, OpenGl.GL_ONE_MINUS_SRC_ALPHA)
        OpenGl.Clear(GlClearBit.Color ||| GlClearBit.Depth)
        OpenGl.Enable(GlCapability.DepthTest)
        OpenGl.ClearColor(f4 0.2f 0.3f 0.3f 1f)

        let fonts = 
            [
                {
                    Name = "default";
                    Path = "fonts/atkinson-hyperlegible/AtkinsonHyperlegible-Regular.ttf";
                    Size = 12f;
                }
            ]
        
        let images = 
            [
                {
                    Name = "bird";
                    Path = "./images/bird.png";
                    Uv = {
                        u0 = 0f;
                        v0 = 0f;
                        u1 = 1f;
                        v1 = 1f;
                    }
                }
            ]

        let renderer = initializeRenderer fonts images

        let mutable currentPointerState = buildPointerState window None

        let measureFont = (fun (fontId: FontId) (s: string) ->
            renderer.FontInfo
            |> Map.tryFind fontId
            |> Option.map (fun font ->
                let w,h = measureText font s
                fontDim (float32 w) (float32 h)
            )
            |> Option.defaultValue (fontDim 0f 0f)
        )

        let ec = elementContext width height measureFont currentPointerState

        let mutable previousTime = Glfw.Time

        let mutable state = init ()
    
        let mutable showDebug = false

        while not window.ShouldClose do
            Glfw.PollEvents()
            OpenGl.Clear(GlClearBit.Color ||| GlClearBit.Depth)
            OpenGl.Disable(GlCapability.DepthTest)
            OpenGl.DepthMask(false)

            keys
            |> Map.tryFind GlfwKey.D
            |> Option.iter (fun action ->
                match action with
                | GlfwKeyAction.Release ->
                    showDebug <- not showDebug
                | _ -> ()
            )

            let now = Glfw.Time
            let timeDelta = now - previousTime
            previousTime <- now

            let leftButton = window.GetMouseButton (GlfwMouseButton.Left)
            let rightButton = window.GetMouseButton (GlfwMouseButton.Right)
            let pointerState : ImmediatePointerState =
                {
                    Position = vec (float32 window.CursorX) (float32 window.CursorY)
                    LeftButtonState = if leftButton = GlfwButtonAction.Press then CurrentlyPressed else CurrentlyReleased;
                    RightButtonState = if rightButton = GlfwButtonAction.Press then CurrentlyPressed else CurrentlyReleased;
                }
            ec.UpdatePointerState pointerState

            ec.UpdateMouseScroll scrollDelta (float32 timeDelta)
            scrollDelta <- vec 0f 0f

            buildFlax state (fun message ->
                fun () ->
                    state <- handleMessage state message
            )
            |> build ec (0f, 0f) showDebug
            |> handleRenderCommands renderer (float32 width) (float32 height)
            |> ignore

            window.SwapBuffers();
            keys <- Map.empty
        
        unloadRenderer renderer
    
    let exit () =
        SdlTtf.Quit ()
        Glfw.Terminate()

    let start () =
        initProgram ()

        try
            run ()
        finally
            exit ()

    [<EntryPoint>]
    let main args =
        start ()
        0