namespace Flax.Renderers.Brutal

open System
open Microsoft.FSharp.NativeInterop
open Brutal
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Brutal.SdlApi
open Brutal.SdlApi.Ttf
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
    
    type TextVertex =
        struct
            val Position: float2
            val Uv: float2

            new (position, uv) =
                { Position = position; Uv = uv }
        end
    
    let textProgram () =
        use vertexShader =
            OpenGl
                .CreateShader(GlShaderType.Vertex)
                .SetSource(
                    """
                    #version 410 core
                    precision mediump float;
                    layout (location = 0) in vec2 aPos;
                    layout (location = 1) in vec2 aUV;
                    uniform vec2 uScreen;
                    out vec2 vUV;
                    void main() {
                        vec2 ndc = (aPos / uScreen) * 2.0 - 1.0;
                        ndc.y = -ndc.y;
                        gl_Position = vec4(ndc, 0.0, 1.0);
                        vUV = aUV;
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
                    precision mediump float;
                    in vec2 vUV;
                    uniform sampler2D uTex;
                    out vec4 fragColor;
                    void main() {
                        fragColor = texture(uTex, vUV);
                    }
                    """
                )
                .Compile()

        OpenGl.CreateProgram().Attach(new System.Span<GlShader> [|vertexShader; fragmentShader|]).Link()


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

        let fontPath = "fonts/atkinson-hyperlegible/AtkinsonHyperlegible-Regular.ttf"
        let font = SdlTtf.OpenFont(fontPath, 45f)

        let surfacePtr = SdlTtf.RenderTextBlended(font, "Test Font Loaded", unativeint 0, new SdlColor ( r = 255uy, g = 255uy, b = 255uy, a = 255uy ))
        let surface = NativePtr.read surfacePtr

        let glTextures = [|Unchecked.defaultof<GlTexture>|]
        OpenGl.GenTextures(glTextures)
        OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, glTextures[0].Id)

        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MIN_FILTER, int OpenGl.GL_LINEAR)
        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MAG_FILTER, int OpenGl.GL_LINEAR)

        let convertedPtr = Sdl.PInvoke.ConvertSurface(surfacePtr, SdlPixelFormat.Rgba32)
        let converted = NativePtr.read convertedPtr

        // let convertedSurfacePtr = Sdl.PInvoke.CreateSurface(surface.w, surface.h, SdlPixelFormat.Rgba32)
        // Sdl.PInvoke.BlitSurface(surfacePtr, NativePtr.nullPtr, convertedSurfacePtr, NativePtr.nullPtr) |> ignore
        // let converted = NativePtr.read convertedSurfacePtr

        OpenGl.TexImage2D(OpenGl.GL_TEXTURE_2D, 0, int OpenGl.GL_RGBA,
            converted.w, converted.h, 0, OpenGl.GL_RGBA, OpenGl.GL_UNSIGNED_BYTE, converted.pixels)
        // OpenGl.TexImage2D(OpenGl.GL_TEXTURE_2D, 0, int OpenGl.GL_RGBA8,
        //     surface.w, surface.h, 0, OpenGl.GL_BGRA, OpenGl.GL_UNSIGNED_INT_8_8_8_8_REV, surface.pixels)

        font.Dispose ()
        Sdl.PInvoke.DestroySurface(surfacePtr)
        // Sdl.PInvoke.DestroySurface(convertedSurfacePtr)

        let programs = initializeOpenGl ()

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

        let textProgram = textProgram()

        let textVertexArray = OpenGl.GenVertexArray().Bind()
        let textVertexBuffer = OpenGl.GenBuffer()
        textVertexBuffer.Bind(GlBindTarget.ArrayBuffer) |> ignore
        let tx = 100f
        let tw= float32 surface.w
        let ty = 100f
        let th = float32 surface.h
        OpenGl.BufferData(GlBindTarget.ArrayBuffer, [|
            new TextVertex(f2 tx ty, f2 0f 0f)
            new TextVertex(f2 (tx + tw) ty, f2 1f 0f)
            new TextVertex(f2 tx (ty + th), f2 0f 1f)
            new TextVertex(f2 tx (ty + th), f2 0f 1f)
            new TextVertex(f2 (tx + tw) ty, f2 1f 0f)
            new TextVertex(f2 (tx + tw) (ty + th), f2 1f 1f)
        |], GlBufferUsage.StaticDraw)

        OpenGl.VertexAttribute(new GlAttribute(0u, 2, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<TextVertex>, 0))
        OpenGl.VertexAttribute(new GlAttribute(1u, 2, OpenGl.GL_FLOAT, GlScaling.Float, sizeof<TextVertex>, 2 * sizeof<float32>))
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

            testProgram.Use() 
            |> uniformf2 "uScreen" (f2 (float32 width) (float32 height))
            |> ignore
            testVertexArray.Bind() |> ignore
            OpenGl.Draw(GlTopology.Triangles, 6, 1, 0, 0)

            textProgram.Use()
            |> uniformf2 "uScreen" (f2 (float32 width) (float32 height))
            |> ignore
            textVertexArray.Bind() |> ignore
            OpenGl.ActiveTexture(OpenGl.GL_TEXTURE0)
            OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, glTextures[0].Id)
            OpenGl.Draw(GlTopology.Triangles, 6, 1, 0, 0)

            window.SwapBuffers();
        
        programs.QuadProgram.Dispose()
        testProgram.Dispose()
        textProgram.Dispose()
        OpenGl.DeleteVertexArrays(span [|testVertexArray;textVertexArray;programs.QuadVAO|])
        OpenGl.DeleteBuffers(span [|testVertexBuffer;textVertexBuffer;programs.QuadVBO;programs.QuadInstanceVBO|])
        OpenGl.DeleteTextures(span glTextures)
    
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