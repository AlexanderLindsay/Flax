namespace Flax.Renderers.Brutal

open System
open Brutal.GlfwApi
open Brutal.OpenGlApi
open Brutal.Numerics
open Wrappers
open Flax.Helpers
open Flax.Models
open Flax.ElementContextModels
open Flax.Attributes.Models
open Models

module Renderer =
    
    //define position of vertex shader attributes
    let VTX_ATTR_QUAD_POS = 0u
    let VTX_ATTR_QUAD_RECT = 1u
    let VTX_ATTR_QUAD_COLOR = 2u
    let VTX_ATTR_QUAD_UV = 3u
    let VTX_ATTR_QUAD_RAD = 4u
    let VTX_ATTR_QUAD_BORDER = 5u
    let VTX_ATTR_QUAD_TEX = 6u

    let VTX_ATTR_GLYPH_POS = 0u
    let VTX_ATTR_GLYPH_UV = 1u
    let VTX_ATTR_GLYPH_COLOR = 2u
    let VTX_ATTR_GLYPH_TEX = 3u

    let emptyUv = {
        u0 = 0f
        v0 = 0f
        u1 = 0f
        v1 = 0f
    }

    let rect (box: BoundingBox) uv texId (color: float4) (radii: CornerRadius) =
        new RectInstance (
            box.X, box.Y, box.Width, box.Height,
            uv.u0, uv.v0, uv.u1, uv.v1,
            color.R, color.G, color.B, color.A,
            radii.TopLeft, radii.TopRight, radii.BottomLeft, radii.BottomRight,
            0f, 0f, 0f, 0f, //rect borders are empty
            texId
            )
    
    let borders (box: BoundingBox) (color: float4) (borders: float4) (radii: CornerRadius) =
        let left = borders.X
        let top = borders.Y
        let right = borders.Z
        let bottom = borders.W

        let x = box.X - left
        let y = box.Y - top
        let w = box.Width + right
        let h = box.Height + bottom

        new RectInstance (
            x, y, w, h,
            0f, 0f, 1f, 1f,
            color.R, color.G, color.B, color.A,
            radii.TopLeft, radii.TopRight, radii.BottomLeft, radii.BottomRight,
            left, right, top, bottom,
            -1f
            )
    
    let setupQuadProgram () =
        //shader from clay gles3 renderer | https://github.com/nicbarker/clay/blob/main/renderers/GLES3/clay_renderer_gles3.h#L115
        use vertexShader =
            OpenGl
                .CreateShader(GlShaderType.Vertex)
                .SetSource(
                    """
                    #version 420 core
                    precision mediump float;
                    layout(location = 0) in vec2 aPos;    // unit quad (0..1)
                    layout(location = 1) in vec4 aRect;   // x,y,w,h (pixels)
                    layout(location = 2) in vec4 aColor;  // rgba
                    layout(location = 3) in vec4 aUV;     // u0,v0,u1,v1
                    layout(location = 4) in vec4 aCornerRadii;
                    layout(location = 5) in vec4 aBorderWidths;
                    layout(location = 6) in float aTexSlot;
                    uniform vec2 uScreen; // screen size in pizels
                    out vec2 vPos;
                    out vec4 vRect;
                    out vec4 vColor;
                    out vec2 vUV;
                    out vec4 vCornerRadii;
                    out vec4 vBorderWidths;
                    out float vTexSlot;
                    void main() {
                        vec2 pos = vec2(aPos.x * aRect.z + aRect.x, aPos.y * aRect.w + aRect.y);
                        vec2 ndc = pos / uScreen * 2.0 - 1.0; // ndc.y increases up; pos y increases down (we will invert)
                        ndc.y = -ndc.y;
                        gl_Position = vec4(ndc, 0.0, 1.0);
                        vPos = aPos;
                        vRect = aRect;
                        vColor = aColor;
                        vUV = mix(aUV.xy, aUV.zw, aPos);
                        vCornerRadii = aCornerRadii;
                        vBorderWidths = aBorderWidths;
                        vTexSlot = aTexSlot;
                    }
                    """
                )
                .Compile();
        
        //shader from clay gles3 renderer | https://github.com/nicbarker/clay/blob/main/renderers/GLES3/clay_renderer_gles3.h#L148
        use fragmentShader =
            OpenGl
                .CreateShader(GlShaderType.Fragment)
                .SetSource(
                    """
                    #version 420 core
                    precision mediump float;
                    in vec2 vPos;
                    in vec4 vRect;
                    in vec4 vColor;
                    in vec2 vUV;
                    in vec4 vCornerRadii;
                    in vec4 vBorderWidths;
                    in float vTexSlot;
                    layout(binding = 0) uniform sampler2D uTex0;
                    layout(binding = 1) uniform sampler2D uTex1;
                    layout(binding = 2) uniform sampler2D uTex2;
                    layout(binding = 3) uniform sampler2D uTex3;
                    out vec4 frag;
                    void main() {
                        // Pixel coordinates in pixel space
                        vec2 pix = vRect.xy + vPos * vRect.zw;
                        float x0 = vRect.x;
                        float y0 = vRect.y;
                        float w  = vRect.z;
                        float h  = vRect.w;
                        // Local position inside the rectangle (0..w, 0..h)
                        vec2 local = pix - vec2(x0, y0);
                        // Original corner radii
                        float tl = vCornerRadii.x;
                        float tr = vCornerRadii.y;
                        float bl = vCornerRadii.z;
                        float br = vCornerRadii.w;
                        // Border thicknesses
                        float L = vBorderWidths.x;
                        float R = vBorderWidths.y;
                        float T = vBorderWidths.z;
                        float B = vBorderWidths.w;
                        bool BORDERS_ARE_INSET = true; // hardcoded as true
                        bool hasBorder = (L > 0.0 || R > 0.0 || T > 0.0 || B > 0.0);
                        float outerAlpha = 1.0;
                        // If it is not a border fragment but a rect or image, then it only has outer borders which are provided
                        // Otherwise the outer border is increased, but the provided border is the inner border
                        // Better to not increase the rounding radius when it is smaller than the border thickness
                        float outer_tl;
                        float outer_tr;
                        float outer_bl;
                        float outer_br;
                        if (BORDERS_ARE_INSET) {
                            // Actual behavior
                            outer_tl = tl;
                            outer_tr = tr;
                            outer_bl = bl;
                            outer_br = br;
                            tl = (tl > min(T, L)) ? tl - min(T, L) : tl;
                            tr = (tr > min(T, R)) ? tr - min(T, R) : tr;
                            bl = (bl > min(B, L)) ? bl - min(B, L) : bl;
                            br = (br > min(B, R)) ? br - min(B, R) : br;
                        } else {
                            // hypothetical behavior - since inset borders is currently hardcoded as true
                            outer_tl = (tl > min(T, L)) ? tl + min(T, L) : tl;
                            outer_tr = (tr > min(T, R)) ? tr + min(T, R) : tr;
                            outer_bl = (bl > min(B, L)) ? bl + min(B, L) : bl;
                            outer_br = (br > min(B, R)) ? br + min(B, R) : br;
                        }
                        if (outer_tl > 0.0 && local.x < outer_tl && local.y < outer_tl)
                            outerAlpha = step(length(local - vec2(outer_tl, outer_tl)), outer_tl);
                        if (outer_tr > 0.0 && local.x > w - outer_tr && local.y < outer_tr)
                            outerAlpha *= step(length(local - vec2(w - outer_tr, outer_tr)), outer_tr);
                        if (outer_bl > 0.0 && local.x < outer_bl && local.y > h - outer_bl)
                            outerAlpha *= step(length(local - vec2(outer_bl, h - outer_bl)), outer_bl);
                        if (outer_br > 0.0 && local.x > w - outer_br && local.y > h - outer_br)
                            outerAlpha *= step(length(local - vec2(w - outer_br, h - outer_br)), outer_br);
                        if (outerAlpha < 0.5)
                            discard;
                        // ---------- Border logic ------------
                        if (hasBorder) {
                            float iw = w - L - R;
                            float ih = h - T - B;
                            vec2 innerLocal = local - vec2(L, T);
                            // Check if pixel is inside inner rounded rect
                            bool insideInner = true;
                            // Top Left
                            if (tl > 0.0 && innerLocal.x < tl && innerLocal.y < tl)
                                insideInner = (length(innerLocal - vec2(tl, tl)) <= tl);
                            // Top Right
                            if (tr > 0.0 && innerLocal.x > iw - tr && innerLocal.y < tr)
                                insideInner = insideInner && (length(innerLocal - vec2(iw - tr, tr)) <= tr);
                            // Bottom Left
                            if (bl > 0.0 && innerLocal.x < bl && innerLocal.y > ih - bl)
                                insideInner = insideInner && (length(innerLocal - vec2(bl, ih - bl)) <= bl);
                            // Bottom Right
                            if (br > 0.0 && innerLocal.x > iw - br && innerLocal.y > ih - br)
                                insideInner = insideInner && (length(innerLocal - vec2(iw - br, ih - br)) <= br);
                            // Discard pixels inside inner rounded rect
                            if (insideInner && innerLocal.x >= 0.0 && innerLocal.x <= iw && innerLocal.y >= 0.0 && innerLocal.y <= ih)
                                discard;
                            frag = vColor;
                            return;
                        }
                        // ---------- Non-border rectangle or image ------------
                        if (vTexSlot < 0.0) {
                            frag = vColor;
                        } else {
                            int slot = int(vTexSlot + 0.5);
                            if (slot == 0) frag = texture(uTex0, vUV);
                            if (slot == 1) frag = texture(uTex1, vUV);
                            if (slot == 2) frag = texture(uTex2, vUV);
                            if (slot == 3) frag = texture(uTex3, vUV);
                        }
                    }
                    """
                )
                .Compile();

        let quadProgram = OpenGl.CreateProgram().Attach( new System.Span<GlShader> [|vertexShader;fragmentShader|]).Link()
        quadProgram
    
    let setupTextProgram () =
        //shader from clay gles3 renderer | https://github.com/nicbarker/clay/blob/main/renderers/GLES3/clay_renderer_gles3.h#L255
        use vertexShader =
            OpenGl
                .CreateShader(GlShaderType.Vertex)
                .SetSource(
                    """
                    #version 420 core
                    precision mediump float;
                    layout(location = 0) in vec2 aPos;
                    layout(location = 1) in vec2 aUV;
                    layout(location = 2) in vec4 aColor;
                    layout(location = 3) in float aTexSlot;
                    uniform vec2 uScreen;
                    out vec2 vUV;
                    out vec4 vColor;
                    out float vTexSlot;
                    void main() {
                        vec2 ndc = (aPos / uScreen) * 2.0 - 1.0;
                        gl_Position = vec4(ndc * vec2(1.0, -1.0), 0.0, 1.0);
                        vUV = aUV;
                        vColor = aColor;
                        vTexSlot = aTexSlot;
                    }
                    """
                )
                .Compile()

        //shader from clay gles3 renderer | https://github.com/nicbarker/clay/blob/main/renderers/GLES3/clay_renderer_gles3.h#L275
        use fragmentShader =
            OpenGl
                .CreateShader(GlShaderType.Fragment)
                .SetSource(
                    """
                    #version 420 core
                    precision mediump float;
                    in vec2 vUV;
                    in vec4 vColor;
                    in float vTexSlot;
                    layout(binding = 0) uniform sampler2D uTex0;
                    layout(binding = 1) uniform sampler2D uTex1;
                    layout(binding = 2) uniform sampler2D uTex2;
                    layout(binding = 3) uniform sampler2D uTex3;
                    out vec4 fragColor;
                    void main() {
                        int slot = int(vTexSlot + 0.5);
                        float coverage;
                        if (slot == 0) coverage = texture(uTex0, vUV).a;
                        if (slot == 1) coverage = texture(uTex1, vUV).a;
                        if (slot == 2) coverage = texture(uTex2, vUV).a;
                        if (slot == 3) coverage = texture(uTex3, vUV).a;
                        fragColor = vec4(vColor.rgb, vColor.a * coverage);
                    }
                    """
                )
                .Compile()

        let textProgram = OpenGl.CreateProgram().Attach( new System.Span<GlShader> [|vertexShader;fragmentShader|]).Link()
        textProgram
    
    let setupFloatVertexAttributeD location count stride offset divisor =
        OpenGl.EnableVertexAttribArray(location)
        OpenGl.VertexAttribute(new GlAttribute(location, count, OpenGl.GL_FLOAT, GlScaling.Float, stride, offset))
        OpenGl.VertexAttribDivisor(location, divisor)

    let setupFloatVertexAttribute location count stride offset =
        OpenGl.EnableVertexAttribArray(location)
        OpenGl.VertexAttribute(new GlAttribute(location, count, OpenGl.GL_FLOAT, GlScaling.Float, stride, offset))

    let initializeRenderer fonts images =

        let quadProgram = setupQuadProgram ()

        quadProgram.Use()
        |> ignore

        // create unit quad VBO (0..1)
        let quadVerts = [| 0f; 0f; 1f; 0f; 1f; 1f; 0f; 1f|]
        let quadVAO = 
            OpenGl.GenVertexArray().Bind()
        let quadVBO =
            OpenGl.GenBuffer()
                .Bind(GlBindTarget.ArrayBuffer)
        OpenGl.BufferData(GlBindTarget.ArrayBuffer, quadVerts, GlBufferUsage.StaticDraw)

        // setup vertex shader attributes
        setupFloatVertexAttributeD VTX_ATTR_QUAD_POS 2 (2 * sizeof<float32>) 0 0u

        quadVAO.Bind() |> ignore
        let quadInstanceVBO = 
            OpenGl.GenBuffer()
                .Bind(GlBindTarget.ArrayBuffer)

        let stride = sizeof<RectInstance>
        setupFloatVertexAttributeD VTX_ATTR_QUAD_RECT 4 stride 0 1u
        setupFloatVertexAttributeD VTX_ATTR_QUAD_COLOR 4 stride (4 * sizeof<float32>) 1u
        setupFloatVertexAttributeD VTX_ATTR_QUAD_UV 4 stride (8 * sizeof<float32>) 1u
        setupFloatVertexAttributeD VTX_ATTR_QUAD_RAD 4 stride (12 * sizeof<float32>) 1u
        setupFloatVertexAttributeD VTX_ATTR_QUAD_BORDER 4 stride (16 * sizeof<float32>) 1u
        setupFloatVertexAttributeD VTX_ATTR_QUAD_TEX 1 stride (20 * sizeof<float32>) 1u

        let textProgram = setupTextProgram ()

        let textVAO =
            OpenGl.GenVertexArray()
                .Bind()
        
        let textVBO =
            OpenGl.GenBuffer()
                .Bind(GlBindTarget.ArrayBuffer)
        
        let textStride = sizeof<GlyphVtx>
        setupFloatVertexAttribute VTX_ATTR_GLYPH_POS 2 textStride 0
        setupFloatVertexAttribute VTX_ATTR_GLYPH_UV 2 textStride (2 * sizeof<float32>)
        setupFloatVertexAttribute VTX_ATTR_GLYPH_COLOR 4 textStride (4 * sizeof<float32>)
        setupFloatVertexAttribute VTX_ATTR_GLYPH_TEX 1 textStride (8 * sizeof<float32>)

        textProgram.Use()
        |> ignore

        let fontTextures = 
            [1 .. 4]
            |> List.map (fun _ -> Unchecked.defaultof<GlTexture>)
            |> List.toArray
        OpenGl.GenTextures(fontTextures)

        let fontMap = 
            fonts
            |> List.fold (fun fm fi -> Text.loadFont fi fm) Map.empty
        
        let imageTextures =
            images
            |> List.map (fun _ -> Unchecked.defaultof<GlTexture>)
            |> List.toArray
        OpenGl.GenTextures(imageTextures)

        let imageMap =
            images
            |> List.zip (List.ofArray imageTextures)
            |> List.fold (fun im (gl, ii) ->
                Image.loadImage ii gl im
            ) Map.empty

        {
            QuadProgram = quadProgram
            TextProgram = textProgram
            QuadVAO = quadVAO
            QuadVBO = quadVBO
            QuadInstanceVBO = quadInstanceVBO
            TextVAO = textVAO
            TextVBO = textVBO
            ImageTextures = imageMap
            FontInfo = fontMap
            FontTextures = fontTextures
        }
    
    let initRenderData width height =
        {
            DrawCount = 0
            Screen = f2 width height
            Images = []
            Fonts = []
            UsedTexureIds = []
            Rectangles = []
            Glyphs = []
        }
    
    let renderText renderer renderData =
        let hasText =
            renderData.Glyphs
            |> List.isEmpty
            |> not
        
        match hasText with
        | false -> renderData
        | true ->
            let textProgram =
                renderer
                    .TextProgram
                    .Use()
            
            renderData.Fonts
            |> List.iteri (fun i fontId ->
                OpenGl.ActiveTexture(GlEnum <| OpenGl.GL_TEXTURE0 + (uint32 i))
                OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, fontId)
            )

            textProgram
            |> uniformf2 "uScreen" renderData.Screen
            |> ignore

            renderer.TextVAO.Bind()
            |> ignore

            renderer.TextVBO.Bind(GlBindTarget.ArrayBuffer)
            |> ignore

            let glyphArray =
                renderData.Glyphs
                |> List.toArray

            OpenGl.BufferData<GlyphVtx>(GlBindTarget.ArrayBuffer, glyphArray, GlBufferUsage.DynamicDraw)
            OpenGl.Draw(GlTopology.Triangles,glyphArray.Length, 0, 0, 0)

            { renderData with DrawCount = renderData.DrawCount + 1; Fonts = []; Glyphs = []; UsedTexureIds = [] }
    
    let renderRectangles renderer renderData =
        let hasRectangles = 
            renderData.Rectangles
            |> List.isEmpty
            |> not
        
        match hasRectangles with
        | false -> renderData
        | true ->
            let quadProgram = 
                renderer
                    .QuadProgram
                    .Use()
            
            renderData.Images
            |> List.iteri (fun i imageId ->
                OpenGl.ActiveTexture(GlEnum <| OpenGl.GL_TEXTURE0 + (uint32 i))
                OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, imageId)
            )

            quadProgram
            |> uniformf2 "uScreen" renderData.Screen
            |> ignore

            renderer.QuadVAO.Bind()
            |> ignore

            renderer.QuadInstanceVBO.Bind(GlBindTarget.ArrayBuffer)
            |> ignore

            let count = renderData.Rectangles.Length
            let rectArray =
                renderData.Rectangles
                |> List.rev
                |> List.toArray
            OpenGl.BufferData<RectInstance>(GlBindTarget.ArrayBuffer, rectArray, GlBufferUsage.DynamicDraw)

            OpenGl.Draw(GlTopology.TriangleFan, 4, count, 0,  0)

            //update draw count and clear drawn images/rects
            { renderData with DrawCount = renderData.DrawCount + 1; Images = []; Rectangles = [] }
    
    let enableScissor (screen: float2) boundingBox =
        let x = int boundingBox.X
        let y = int <| screen.Y - (boundingBox.Y + boundingBox.Height)
        let w = int boundingBox.Width
        let h = int boundingBox.Height

        OpenGl.Enable(GlCapability.ScissorTest)
        OpenGl.Scissor(x,y,w,h)
    
    let disableScissor () =
        OpenGl.Disable(GlCapability.ScissorTest)

    let handleRenderCommands renderer width height (commands: RenderCommand list) =
        //go through list of commands
        //acculumlate rects and text opengl data
        //when scissors is started or ended draw out data
        //shader only supports loading 4 images at once, so draw when that limit is reached
        //at the end draw out any remaining data
        let lastRenderData = 
            commands
            |> List.fold (fun state cmd ->
                match cmd.RenderType with
                | Text textData -> 
                    let color = floatColor textData.TextColor

                    renderer.FontInfo
                    |> Map.tryFind textData.FontId
                    |> Option.bind (fun font ->
                        renderer.FontTextures
                        |> Array.where (fun tex ->
                            state.UsedTexureIds
                            |> List.contains tex.Id
                            |> not
                        )
                        |> Array.tryHead
                        |> Option.map (fun tex ->
                            let x = cmd.BoundingBox.X
                            let y = cmd.BoundingBox.Y
                            let w = cmd.BoundingBox.Width
                            let h = cmd.BoundingBox.Height
                            let color = floatColor textData.TextColor
                            Text.textToTexture (int w) (int h) font textData.Text tex.Id

                            let textureIndex = 
                                state.Fonts
                                |> List.length
                                |> float32

                            let vertexes =
                                Text.buildTextGlyphs (floor x) (floor y) w h color textureIndex
                            
                            let state' =
                                { state with 
                                    UsedTexureIds = tex.Id :: state.UsedTexureIds
                                    Fonts = state.Fonts @ [tex.Id]
                                    Glyphs = state.Glyphs @ vertexes
                                }
                            
                            let available = renderer.FontTextures.Length
                            match state'.UsedTexureIds.Length with
                            | f when f = available ->
                                (renderer, state')
                                ||> renderRectangles
                                |> renderText renderer
                            | _ -> state'
                        )
                    )
                    |> Option.defaultValue state
                | Rectangle rectangeData ->
                    rectangeData.BackgroundColor
                    |> Option.map (fun backgroundColor ->
                        let color = floatColor backgroundColor
                        rect cmd.BoundingBox emptyUv -1f color rectangeData.CornerRadius
                    )
                    |> Option.map (fun rd ->
                        { state with Rectangles = rd :: state.Rectangles }
                    )
                    |> Option.defaultValue state
                | Image imageData ->
                    let state' = 
                        renderer.ImageTextures
                        |> Map.tryFind imageData.ImageId
                        |> Option.map (fun tex ->
                            let color = 
                                imageData.ImageTint
                                |> Option.defaultValue Flax.ColorModule.Colors.Transparent
                                |> floatColor
                            rect cmd.BoundingBox tex.Uv (float32 state.Images.Length) color imageData.CornerRadius, tex.Texture.Id
                        )
                        |> Option.map (fun (rd, texId) ->
                            { state with Rectangles = rd :: state.Rectangles; Images = state.Images @ [texId] }
                        )
                        |> Option.defaultValue state
                    
                    // if have accumulated 32 images then render
                    match state'.Images.Length with
                    | c when c = 4 ->
                        (renderer, state')
                        ||> renderRectangles
                        |> renderText renderer
                    | _ -> state'
                | Border borderData ->
                    let color = floatColor borderData.Borders.BorderColor
                    let widths = floatBorders borderData.Borders
                    let bd = borders cmd.BoundingBox color widths borderData.CornerRadius
                    { state with Rectangles = bd :: state.Rectangles }
                | CustomDisplay custom ->
                    custom.Handler cmd.BoundingBox
                    state
                | ScissorStart ->
                    let state' = 
                        (renderer, state)
                        ||> renderRectangles
                        |> renderText renderer
                    enableScissor state.Screen cmd.BoundingBox
                    state'
                | ScissorEnd ->
                    let state' = 
                        (renderer, state)
                        ||> renderRectangles
                        |> renderText renderer
                    disableScissor ()
                    state'
            ) (initRenderData width height)
        
        lastRenderData
        |> renderRectangles renderer
        |> renderText renderer

    let buildButtonState current previous =
        match previous with
        | None ->
            if current then PressedThisFrame else Released
        | Some p ->
            match (current, p) with
            | (true, PressedThisFrame) -> Pressed
            | (true, Pressed) -> Pressed
            | (true, Released) -> PressedThisFrame
            | (true, ReleasedThisFrame) -> PressedThisFrame
            | (false, Pressed) -> ReleasedThisFrame
            | (false, PressedThisFrame) -> ReleasedThisFrame
            | (false, ReleasedThisFrame) -> Released
            | (false, Released) -> Released

    let buildPointerState (window: GlfwWindow) previous =
        let position = vec (float32 window.CursorX) (float32 window.CursorY)
        
        let isLeftDown =
            window.GetMouseButton(GlfwMouseButton.Left) = GlfwButtonAction.Press

        let isRightDown =
            window.GetMouseButton(GlfwMouseButton.Right) = GlfwButtonAction.Press
        
        let leftState =
            previous
            |> Option.map (fun s -> s.LeftButtonState)
            |> buildButtonState isLeftDown

        let rightState =
            previous
            |> Option.map (fun s -> s.RightButtonState)
            |> buildButtonState isRightDown
        
        {
            Position = position;
            LeftButtonState = leftState;
            RightButtonState = rightState;
        }
    
    let unloadRenderer renderer =

        renderer.QuadProgram.Dispose()
        renderer.TextProgram.Dispose()
        OpenGl.DeleteVertexArrays(span [|renderer.QuadVAO|])
        OpenGl.DeleteBuffers(span [|renderer.QuadVBO;renderer.QuadInstanceVBO|])

        let glTexturesToDelete = 
            renderer.ImageTextures
            |> Map.toArray
            |> Array.map snd
            |> Array.map (fun ti -> ti.Texture)
            |> Array.append renderer.FontTextures
        OpenGl.DeleteTextures(span glTexturesToDelete)

        renderer.FontInfo
        |> Map.toList
        |> List.iter (fun p ->
            let _, f = p
            f.Dispose()
        )