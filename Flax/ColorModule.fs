module Flax.ColorModule

type Color =
    struct
        val R: int
        val G: int
        val B: int
        val A: int
        new (r, g, b, a) = { R = r; G = g; B = b; A = a; }
    end

let color r g b a =
    new Color (r,g,b,a)

module Colors =
    let Transparent = color 0 0 0 0
    let Black = color 0 0 0 255
    let Gray = color 50 50 50 255
    let Red = color 230 41 55 255
    let Blue = color 0 121 241 255
    let White = color 255 255 255 255
    let Pink = color 245 40 145 255

    let Custom r g b a =
        color r g b a