namespace Flax.Renderers.Brutal

open Microsoft.FSharp.NativeInterop
open Brutal.OpenGlApi
open Brutal.SdlApi
open Brutal.Numerics
open Brutal.SdlApi.Ttf
open Models

module Text =

    let loadFont fontInfo fonts =
        let font = SdlTtf.OpenFont(fontInfo.Path, fontInfo.Size)

        fonts
        |> Map.add fontInfo.Name font

    let measureText font (text: string) =
        #nowarn 9
        let mutable measuredWidth = 0
        use measuredWidthPtr= fixed &measuredWidth
        let mutable measuredHeight = 0
        use measuredHeightPtr = fixed &measuredHeight
        #warnon 9

        text.Split("\n")
        |> Array.map (fun txt ->
            let measured = SdlTtf.GetStringSize(font, txt, unativeint 0, measuredWidthPtr, measuredHeightPtr)
            if measured then (measuredWidth, measuredHeight) else (0, 0)
        )
        |> Array.fold (fun (mw, sh) (w, h) ->
            (max mw w), sh + h
        ) (0, 0)
    
    let writeTextToTexture font text offset =
        //set color to white and control it with the shader
        let color = new SdlColor ( r = 255uy, g = 255uy, b = 255uy, a = 255uy )

        #nowarn 9
        let surfacePtr = SdlTtf.RenderTextBlended(font, text, unativeint 0, color)
        let convertedPtr = Sdl.PInvoke.ConvertSurface(surfacePtr, SdlPixelFormat.Rgba32)
        let converted = NativePtr.read convertedPtr
        #warnon 9

        let width = converted.w
        let height = converted.h
        OpenGl.TexSubImage2D(OpenGl.GL_TEXTURE_2D, 0, 0, offset, width, height, 
            OpenGl.GL_RGBA, OpenGl.GL_UNSIGNED_BYTE, converted.pixels)

        Sdl.PInvoke.DestroySurface(surfacePtr)
        Sdl.PInvoke.DestroySurface(convertedPtr)
        offset + height
    
    let textToTexture width height font (text: string) textureId =

        OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, textureId)
        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MIN_FILTER, int OpenGl.GL_LINEAR)
        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MAG_FILTER, int OpenGl.GL_LINEAR)

        let blank = Array.zeroCreate<byte> (width * height * 4)
        #nowarn 9
        let fixedBlank = fixed blank
        OpenGl.TexImage2D(OpenGl.GL_TEXTURE_2D, 0, int OpenGl.GL_RGBA,
            width, height, 0, OpenGl.GL_RGBA, OpenGl.GL_UNSIGNED_BYTE, NativePtr.toVoidPtr fixedBlank)
        #warnon 9

        text.Split("\n")
        |> Array.fold (fun offset line ->
            writeTextToTexture font line offset
        ) 0
        |> ignore
        
    let buildTextGlyphs x y width height (color: float4) tex =
        [
            new GlyphVtx(x, y, 0f, 0f, color.R, color.G, color.B, color.A, tex)
            new GlyphVtx(x + width, y, 1f, 0f, color.R, color.G, color.B, color.A, tex)
            new GlyphVtx(x, y + height, 0f, 1f, color.R, color.G, color.B, color.A, tex)
            new GlyphVtx(x, y + height, 0f, 1f, color.R, color.G, color.B, color.A, tex)
            new GlyphVtx(x + width, y, 1f, 0f, color.R, color.G, color.B, color.A, tex)
            new GlyphVtx(x + width, y + height, 1f, 1f, color.R, color.G, color.B, color.A, tex)
        ]