namespace Flax.Renderers.Brutal

open Brutal.OpenGlApi
open Brutal.SdlApi.Ttf
open Brutal.Numerics
open Flax.Attributes.Models

module Models =

    type TextureUv =
        {
            u0: float32;
            v0: float32;
            u1: float32;
            v1: float32;
        }

    type TextureInfo =
        {
            Uv: TextureUv
            Texture: GlTexture;
        }
    
    type ImageInfo =
        {
            Name: string
            Path: string
            Uv: TextureUv
        }
    
    type FontInfo =
        {
            Name: string
            Path: string
            Size: float32
        }
    
    type RectInstance =
        struct
            // rect
            val x: float32
            val y: float32
            val w: float32
            val h: float32
            // color
            val r: float32
            val g: float32
            val b: float32
            val a: float32
            // atlas region
            val u0: float32
            val v0: float32
            val u1: float32
            val v1: float32
            // corner radius
            val radiusTL: float32
            val radiusTR: float32
            val radiusBL: float32
            val radiusBR: float32
            // border widths
            val borderL: float32
            val borderR: float32
            val borderT: float32
            val borderB: float32
            // texture atlas to take an image from
            val texToUse: float32
            new(x,y,w,h,u0,v0,u1,v1,r,g,b,a,tl,tr,bl,br,left,right,top,bottom,tex) = 
                { 
                    x = x;
                    y = y;
                    w = w;
                    h = h;
                    r = r;
                    g = g;
                    b = b;
                    a = a;
                    u0 = u0;
                    v0 = v0;
                    u1 = u1;
                    v1 = v1;
                    radiusTL = tl;
                    radiusTR = tr;
                    radiusBL = bl;
                    radiusBR = br; 
                    borderL = left;
                    borderR = right;
                    borderT = top;
                    borderB = bottom;
                    texToUse = tex;
                }
        end
    
    type GlyphVtx =
        struct
            val x: float32
            val y: float32
            val u: float32
            val v: float32
            val r: float32
            val g: float32
            val b: float32
            val a: float32
            val atlasTexUnit: float32
            new (x, y, u, v, r, g, b, a, tex) =
                {
                    x = x;
                    y = y;
                    u = u;
                    v = v;
                    r = r;
                    g = g;
                    b = b;
                    a = a;
                    atlasTexUnit = tex;
                }
        end
    
    type RendererState =
        {
            QuadProgram: GlProgram
            TextProgram: GlProgram
            QuadVAO: GlVertexArray
            QuadVBO: GlBuffer
            QuadInstanceVBO: GlBuffer
            TextVAO: GlVertexArray
            TextVBO: GlBuffer
            ImageTextures: Map<ImageId, TextureInfo>
            FontInfo: Map<string, TtfFont>
            FontTextures: GlTexture array
        }
    
    type RenderData =
        {
            DrawCount: int
            Screen: float2
            Images: uint32 list //only 32 available at once, if reach limit then draw
            Fonts: uint32 list
            UsedTexureIds: uint32 list
            Rectangles: RectInstance list
            Glyphs: GlyphVtx list
        }