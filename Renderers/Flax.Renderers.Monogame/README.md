# Flax Monogame Renderer

A renderer for flax that built using [Monogame](https://monogame.net/).

## How it works

Draws everything but the text using the `DrawIndexedPrimitives` method. Loops over the rendercommands, batching rectangles that share the same texture. When the texture changes, or text needs to be displayed, start a new batch. Then loop over the batches and draw them. There are text batches that use the `SpriteBatch.DrawString` method and clip batches that start or stop the `ScissorRectangle`. Expects to have access to two Maps, one of ImageId (a string) to a Texture2D, and one of a FontId (a string) to a SpriteFont. Two `RasterizerState` objects and one `BasicEffect` object are also needed, so that they aren't recreated each render.