module Flax.Models

type Color =
    struct
        val R: int
        val G: int
        val B: int
        val A: int
        new (r, g, b, a) = { R = r; G = g; B = b; A = a; }
    end

type BoundingBox = {
    X: float32
    Y: float32
    Width: float32
    Height: float32
}