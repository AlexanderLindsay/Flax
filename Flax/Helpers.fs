module Flax.Helpers
open System.Numerics

let floatMax = System.Single.MaxValue
let epsilon = 0.01f

let withInEpsilon a b =
    let diff = a - b
    diff < epsilon && diff > -epsilon

let vec x y =
    new Vector2 (x,y)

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
    max minValue value
    |> min maxValue