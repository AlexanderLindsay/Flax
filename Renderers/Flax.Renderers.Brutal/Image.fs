namespace Flax.Renderers.Brutal

open Microsoft.FSharp.NativeInterop
open Brutal.OpenGlApi
open Brutal.TextureApi
open Models

module Image =

    let loadImage (imageInfo: ImageInfo) (glTexture: GlTexture) images =
        let texture = TextureLoader.LoadFromFile(imageInfo.Path)

        OpenGl.BindTexture(OpenGl.GL_TEXTURE_2D, glTexture.Id)

        let textureWidth = texture.Extent.X
        let textureHeight = texture.Extent.Y

        #nowarn 9
        let data = fixed texture.ImageData(0, 0, 0)
        OpenGl.TexImage2D(OpenGl.GL_TEXTURE_2D, 0, int OpenGl.GL_RGBA8,
            textureWidth, textureHeight, 0, OpenGl.GL_RGBA, OpenGl.GL_UNSIGNED_BYTE, NativePtr.toVoidPtr data)
        #warnon 9

        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MIN_FILTER, int OpenGl.GL_LINEAR)
        OpenGl.TexParameterFloat(OpenGl.GL_TEXTURE_2D, OpenGl.GL_TEXTURE_MAG_FILTER, int OpenGl.GL_LINEAR)

        TextureLoader.Unload(texture)

        let image = 
            {
                Uv = imageInfo.Uv
                Texture = glTexture
            }
        
        images
        |> Map.add imageInfo.Name image