module Tests.Generators

open Expecto
open Flax.Attributes.Models
open FsCheck.FSharp

let normalFloatTo32 (nf: FsCheck.NormalFloat) =
    nf.Get
    |> float32

type SizingAxisGen =
    static member SizingAxis () =
        Gen.oneof [
            ArbMap.defaults |> ArbMap.generate<FsCheck.NormalFloat> |> Gen.map normalFloatTo32 |> Gen.two |> Gen.map (fun t -> Fit t)
            ArbMap.defaults |> ArbMap.generate<FsCheck.NormalFloat> |> Gen.map normalFloatTo32 |> Gen.two |> Gen.map (fun t -> Grow t)
            ArbMap.defaults |> ArbMap.generate<FsCheck.NormalFloat> |> Gen.map normalFloatTo32 |> Gen.map (fun s -> Fixed s)
            ArbMap.defaults |> ArbMap.generate<FsCheck.NormalFloat> |> Gen.map normalFloatTo32 |> Gen.filter (fun p -> p >= 0f || p <= 1f) |> Gen.map (fun p -> Percent p)
        ]
        |> Arb.fromGen

let sizingConfig =
    { FsCheckConfig.defaultConfig with 
        arbitrary = [typeof<SizingAxisGen>]
    }

type ColorGen =
    static member Color () =
        ArbMap.defaults |> ArbMap.generate<int> |> Gen.filter (fun i -> i >= 0 && i <= 255) |> Gen.four |> Gen.map (fun t -> 
            let r,g,b,a = t
            Flax.ColorModule.color r g b a
        )
        |> Arb.fromGen

let colorGenConfig =
    { FsCheckConfig.defaultConfig with 
        arbitrary = [typeof<ColorGen>]
    }

type InvalidColorGen =
    static member Color () =
        ArbMap.defaults |> ArbMap.generate<int> |> Gen.four |> Gen.map (fun t -> 
            let r,g,b,a = t
            Flax.ColorModule.color r g b a
        )
        |> Arb.fromGen

let invalidColorGenConfig =
    { FsCheckConfig.defaultConfig with 
        arbitrary = [typeof<InvalidColorGen>]
    }