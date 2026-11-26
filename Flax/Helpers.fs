module Flax.Helpers

open Models
open System.Numerics

let floatMax = System.Single.MaxValue
let epsilon = 0.01f

let withInEpsilon a b =
    let diff = a - b
    diff < epsilon && diff > -epsilon

let buildBox x y width height =
    {
        X = x
        Y = y
        Width = width
        Height = height
    }

let vec x y =
    new Vector2 (x,y)

let vec3 x y z =
    new Vector3 (x,y,z)

let defaultToZero v =
    v
    |> Option.defaultValue 0f

let defaultToMax v =
    v
    |> Option.defaultValue floatMax

let pop =
    function
    | i :: l -> Some i, l
    | [] -> None, []

let peek =
    function
    | i :: _ -> Some i
    | [] -> None

let clamp minValue maxValue value =
    min maxValue value
    |> max minValue

let checkInBox (box: BoundingBox) (position: Vector2) =
    let x = box.X <= position.X && (box.X + box.Width) >= position.X
    let y = box.Y <= position.Y && (box.Y + box.Height) >= position.Y
    x && y