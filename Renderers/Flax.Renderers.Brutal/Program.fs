namespace Flax.Renderers.Brutal

open System
open Brutal
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Brutal.SdlApi.Ttf
open Wrappers
open Renderer
open Flax.Helpers
open Flax.FontMeasurement
open Flax.ElementContext
open Flax.ElementContextModels
open Flax.ElementBuilder
open Flax.Attributes.Setup
open Flax.Attributes.Models
open Flax.ColorModule

module BrutalTest =

    type Vertex =
        struct
            val Position: float2
            val Color: float3

            new (position, color) =
                { Position = position; Color = color }
        end

    let testProgram () =
        use vertexShader =
            OpenGl
                .CreateShader(GlShaderType.Vertex)
                .SetSource(
                    """
                    #version 410 core
                    layout (location = 0) in vec2 aPos;
                    layout (location = 1) in vec3 aColor;
                    uniform vec2 uScreen;
                    out vec3 color;
                    void main()
                    {
                        color = aColor;
                        vec2 ndc = (aPos / uScreen) * 2.0 - 1.0;
                        ndc.y = -ndc.y;
                        gl_Position = vec4(ndc, 0.0, 1.0);
                    }
                    """
                )
                .Compile()
        
        use fragmentShader =
            OpenGl
                .CreateShader(GlShaderType.Fragment)
                .SetSource(
                    """
                    #version 410 core
                    in vec3 color;
                    out vec4 FragColor;
                    void main()
                    {
                        FragColor = vec4(color, 1.0);
                    }
                    """
                )
                .Compile()
        
        OpenGl.CreateProgram().Attach(new System.Span<GlShader> [|vertexShader; fragmentShader|]).Link()

    let init () =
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

        window.add_OnKey (GlfwKeyCallback (fun handle key _ _ _ ->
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

        let fontPath = "fonts/atkinson-hyperlegible/AtkinsonHyperlegible-Regular.ttf"
        let font = SdlTtf.OpenFont(fontPath, 12f)

        let mutable currentPointerState = buildPointerState window None
        let measureFont = (fun (fontId: FontId) (s: string) ->
            let w,h = Text.measureText font s
            fontDim (float32 w) (float32 h)
        )
        let ec = elementContext width height measureFont currentPointerState

        let ui = 
            flax "test" [ 
                attrs.pad {
                    All 10us
                } 
                attrs.backgroundColor Colors.Red; 
                attrs.size { Width (fixedSize 100f); Height (fixedSize 100f) }
            ] { 
                flax "rect" [
                    attrs.backgroundColor Colors.White
                ] {
                    flaxText [ txt.fontColor Colors.Black ] "Hello World"
                }
            }

        let fontMap = 
            Map.empty
            |> Map.add "default" font

        let programs = initializeOpenGl fontMap

        use testProgram = testProgram ()

        let testVertexArray = OpenGl.GenVertexArray().Bind()
        let testVertexBuffer = OpenGl.GenBuffer()
        testVertexBuffer.Bind(GlBindTarget.ArrayBuffer) |> ignore
        let rx = 250f
        let ry = 50f
        let rw = 50f
        let rh = 50f
        OpenGl.BufferData(GlBindTarget.ArrayBuffer, [|
            new Vertex(f2 rx ry, f3 0f 0f 1f);
            new Vertex(f2 (rx + rw) ry, f3 0f 1f 0f);
            new Vertex(f2 rx (ry + rh), f3 0f 1f 0f);
            new Vertex(f2 rx (ry + rh), f3 0f 1f 0f);
            new Vertex(f2 (rx + rw) ry, f3 0f 1f 0f);
            new Vertex(f2 (rx + rw) (ry + rh), f3 1f 0f 0f);
        |], GlBufferUsage.StaticDraw)

        OpenGl.VertexAttribute(new GlAttribute(0u, 2, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<Vertex>, 0))
        OpenGl.VertexAttribute(new GlAttribute(1u, 3, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<Vertex>, 2 * sizeof<float32>))
        OpenGl.EnableVertexAttribArray(0u)
        OpenGl.EnableVertexAttribArray(1u)

        let mutable previousTime = Glfw.Time

        while not window.ShouldClose do
            Glfw.PollEvents()
            OpenGl.Clear(GlClearBit.Color ||| GlClearBit.Depth)
            OpenGl.Disable(GlCapability.DepthTest)
            OpenGl.DepthMask(false)

            let now = Glfw.Time
            let timeDelta = now - previousTime
            previousTime <- now

            //TODO: update mouse and scroll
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

            ui
            |> build ec (0f, 0f) true
            |> handleRenderCommands programs (float32 width) (float32 height)
            |> ignore

            testProgram.Use() 
            |> uniformf2 "uScreen" (f2 (float32 width) (float32 height))
            |> ignore
            testVertexArray.Bind() |> ignore
            OpenGl.Draw(GlTopology.Triangles, 6, 1, 0, 0)

            window.SwapBuffers();
        
        programs.QuadProgram.Dispose()
        programs.TextProgram.Dispose()
        testProgram.Dispose()
        OpenGl.DeleteVertexArrays(span [|testVertexArray;programs.QuadVAO|])
        OpenGl.DeleteBuffers(span [|testVertexBuffer;programs.QuadVBO;programs.QuadInstanceVBO|])
        OpenGl.DeleteTextures(span programs.FontTextures)
        programs.FontInfo
        |> Map.toList
        |> List.iter (fun p ->
            let _, f = p
            f.Dispose()
        )
    
    let exit () =
        SdlTtf.Quit ()
        Glfw.Terminate()

    let start () =
        init ()

        try
            run ()
        finally
            exit ()

    [<EntryPoint>]
    let main args =
        start ()
        0