namespace Flax.Renderers.Brutal

open System
open Brutal
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Wrappers
open Renderer

module BrutalTest =

    let init () =
        let wasAlreadyInit = Glfw.Init ()
        match wasAlreadyInit with
        | true -> ()
        | false ->
            let code,message = Glfw.GetError()
            raise <| new InvalidOperationException(sprintf "Failed to initialize GLFW: %A, %s" code message)

    let run () =
        Glfw.WindowHint(GlfwWindowHint.ContextVersionMajor, 4)
        Glfw.WindowHint(GlfwWindowHint.ContextVersionMinor, 1)
        Glfw.WindowHint(GlfwWindowHint.OpenGlProfile, Glfw.Constants.GLFW_OPENGL_CORE_PROFILE)

        if Platform.IsMacOS then Glfw.WindowHint(GlfwWindowHint.Resizable, Glfw.Constants.GLFW_FALSE)

        let mutable windowInfo = 
            GlfwWindow.CreateInfo (Title = "Hello World", Size = new int2 (640, 480), Monitor = GlfwMonitor.Null, Share = null)
        use window = Glfw.CreateWindow (&windowInfo)

        window.MakeContextCurrent()
        Glfw.SwapInterval(1)

        if not (Glad.Initialize (GlGetProcAddressFunc Glfw.PInvoke.GetProcAddress)) then raise <| InvalidOperationException("Failed to initialize OpenGL")

        window.add_OnKey (GlfwKeyCallback (fun handle key _ _ _ ->
            if key = GlfwKey.Escape then handle.ShouldClose <- true
        ))

        OpenGl.ClearColor(f4 0.2f 0.3f 0.3f 1f)

        use program = OpenGl.CreateProgram().Attach( new System.Span<GlShader> [|vertexShader;fragmentShader|]).Link()

        let view = float4x4.CreateLookAt(f3 0f 1f 3f, f3 0f 0f -4f, float3.UnitY)
        let projection = float4x4.CreatePerspectiveFieldOfView(float32 <| Double.DegreesToRadians(60), 640f / 480f, 0.1f, 100f)
        let mutable uniformValue = view * projection

        while not window.ShouldClose do
            Glfw.PollEvents()
            OpenGl.Clear(GlClearBit.Color)
            program.Use() |> ignore
            program.Uniform(
                    //viewProjection in utf-8 bytes
                new ReadOnlySpan<byte> ([|118uy;105uy;101uy;119uy;80uy;114uy;111uy;106uy;101uy;99uy;116uy;105uy;111uy;110uy|]), &uniformValue)
            window.SwapBuffers();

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