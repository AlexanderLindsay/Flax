# Flax Brutal Renderer

A renderer for flax built using the [ahwootech BRUTAL](https://ahwoo.com/brutal) framework. There could be several versions of this since this uses the openGL bindings that brutal provides and there are several other choices provided by brutal. This ends up being a good example for how to create a renderer that utilizes vertexes and shaders.

## How it works

A list of rectangles to render gets built up and when it runs into a limit it draws the current batch of rectangles. The limits are the number of textures the shader is setup to recieve and a change in the scissor rectangle. The basic shape of this renderer is based on the [gles renderer for clay](https://github.com/nicbarker/clay/blob/main/renderers/GLES3/clay_renderer_gles3.h).

### Note

If you are using this as a basis for making something, be sure to follow the Brutal license defined on the (brutal github)[https://github.com/ahwootech/BRUTAL#licence].