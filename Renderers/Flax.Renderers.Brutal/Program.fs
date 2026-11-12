namespace Flax.Renderers.Brutal

open System
open Brutal
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Wrappers
open Renderer
open Flax.FontMeasurement
open Flax.ElementContext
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
                    out vec3 color;
                    void main()
                    {
                        color = aColor;
                        gl_Position = vec4(aPos, 0.0, 1.0);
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

        OpenGl.Viewport(0, 0, width, height)
        OpenGl.Enable(GlCapability.Blend)
        OpenGl.BlendFunc(OpenGl.GL_SRC_ALPHA, OpenGl.GL_ONE_MINUS_SRC_ALPHA)
        OpenGl.Clear(GlClearBit.Color ||| GlClearBit.Depth)
        OpenGl.Enable(GlCapability.DepthTest)
        OpenGl.ClearColor(f4 0.2f 0.3f 0.3f 1f)

        let mutable currentPointerState = buildPointerState window None
        let measureFont = (fun (fontId: FontId) (s: string) ->
            fontDim 0f 0f
        )
        let ec = elementContext width height measureFont currentPointerState

        let ui = 
            flax "test" [ 
                attrs.pad {
                    All 10us
                } 
                attrs.backgroundColor Colors.Red; 
                attrs.size { Width (fixedSize 100f); Height (fixedSize 100f) }
            ] { }

        let programs = initializeOpenGl ()
        use testProgram = testProgram ()

        let testVertexArray = OpenGl.GenVertexArray().Bind()
        let testVertexBuffer = OpenGl.GenBuffer()
        testVertexBuffer.Bind(GlBindTarget.ArrayBuffer) |> ignore
        OpenGl.BufferData(GlBindTarget.ArrayBuffer, [|
            new Vertex(f2 0f 0.5f, f3 1f 0f 0f);
            new Vertex(f2 0.5f -0.5f, f3 0f 1f 0f);
            new Vertex(f2 -0.5f -0.5f, f3 0f 0f 1f);
        |], GlBufferUsage.StaticDraw)

        OpenGl.VertexAttribute(new GlAttribute(0u, 2, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<Vertex>, 0))
        OpenGl.VertexAttribute(new GlAttribute(1u, 3, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<Vertex>, 2 * sizeof<float32>))
        OpenGl.EnableVertexAttribArray(0u)
        OpenGl.EnableVertexAttribArray(1u)

        while not window.ShouldClose do
            Glfw.PollEvents()
            OpenGl.Clear(GlClearBit.Color ||| GlClearBit.Depth)
            OpenGl.Disable(GlCapability.DepthTest)
            OpenGl.DepthMask(false)

            ui
            |> build ec (0f, 0f) true
            |> handleRenderCommands programs (float32 width) (float32 height)
            |> ignore

            testProgram.Use() |> ignore
            testVertexArray.Bind() |> ignore
            OpenGl.Draw(GlTopology.Triangles, 3, 1, 0, 0)

            window.SwapBuffers();
        
        programs.QuadProgram.Dispose()
        OpenGl.DeleteVertexArrays(span [|testVertexArray;programs.QuadVAO|])
        OpenGl.DeleteBuffers(span [|testVertexBuffer;programs.QuadVBO;programs.QuadInstanceVBO|])

    let start () =
        init ()

        try
            run ()
        finally
            Glfw.Terminate();

    [<EntryPoint>]
    let main args =
        start ()
        0