module Tests.Generators

open Expecto
open Flax.Attributes.Models
open Flax.Attributes.Configs
open FsCheck.FSharp
open Flax.Helpers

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

type SizeGen =
    static member Size () =
        Arb.toGen <| SizingAxisGen.SizingAxis ()
        |> Gen.two
        |> Gen.map (fun (w,h) ->
            { Width = w; Height = h }
        )
        |> Arb.fromGen

type PaddingGen =
    static member Padding () =
        ArbMap.defaults |> ArbMap.generate<uint16> |> Gen.four |> Gen.map (fun (l,r,t,b) ->
            { Left = l; Right = r; Top = t; Bottom = b }
        )
        |> Arb.fromGen

let layoutConfig =
    { FsCheckConfig.defaultConfig with 
        arbitrary = [typeof<SizingAxisGen>;typeof<SizeGen>;typeof<PaddingGen>]
    }

type LayoutGen =
    static member Layout () =
        Gen.map4 (fun size padding gap ratio ->
            {
                Sizing = size
                Direction = LeftToRight
                Padding = padding
                Gap = 0us;
                ChildAlignment = {
                    X = Left
                    Y = Top
                }
                AspectRatio = 0f
            }
        ) (Arb.toGen <| SizeGen.Size ()) (Arb.toGen <| PaddingGen.Padding ()) (ArbMap.defaults |> ArbMap.generate<uint16>) (ArbMap.defaults |> ArbMap.generate<FsCheck.NormalFloat> |> Gen.map normalFloatTo32)
        |> Arb.fromGen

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

type BorderSideGen =
    static member BorderSide () =
        Gen.map2 (fun width color ->
            { BorderColor = color; BorderWidth = width }
        ) (ArbMap.defaults |> ArbMap.generate<uint16>) (Arb.toGen <| ColorGen.Color ())
        |> Arb.fromGen

type BorderGen =
    static member Border () =
        BorderSideGen.BorderSide ()
        |> Arb.toGen
        |> Gen.four
        |> Gen.map (fun (left,right,top,bottom) ->
            { 
                LeftBorder = left 
                RightBorder = right
                TopBorder = top
                BottomBorder = bottom
            }
        )
        |> Arb.fromGen

type CornerRadiusGen =
    static member CornerRadius () =
        ArbMap.defaults 
        |> ArbMap.generate<FsCheck.NormalFloat> 
        |> Gen.map normalFloatTo32
        |> Gen.four
        |> Gen.map (fun (tl, tr, bl, br) ->
            { 
                TopLeft = tl
                TopRight = tr
                BottomLeft = bl
                BottomRight = br
            }
        )
        |> Arb.fromGen

type FloatingGen =
    static member Floating () =
        [
            Gen.constant Root
            Gen.constant ElementWithId
        ]
        |> Gen.oneof 
        |> Gen.map5 (fun x y zIndex parentId attachTo ->
                {
                    Offset = vec 0f 0f;
                    Expand = vec x y;
                    ParentId = parentId;
                    ZIndex = zIndex;
                    AttachPointTarget = LeftTop;
                    AttachPointElement = LeftTop;
                    AttachTo = attachTo
                    CaptureMode = Passthrough
                }
        ) 
            (ArbMap.defaults 
            |> ArbMap.generate<FsCheck.NormalFloat> 
            |> Gen.map normalFloatTo32)
            (ArbMap.defaults 
            |> ArbMap.generate<FsCheck.NormalFloat> 
            |> Gen.map normalFloatTo32)
            (ArbMap.defaults 
            |> ArbMap.generate<int16>)
            (ArbMap.defaults 
            |> ArbMap.generate<string>)
        |> Arb.fromGen


let containerArbsConfig =
    { FsCheckConfig.defaultConfig with 
        arbitrary = [
            typeof<FloatingGen>;
            typeof<CornerRadiusGen>;
            typeof<BorderGen>;
            typeof<BorderSideGen>;
            typeof<ColorGen>;
            typeof<LayoutGen>;
            typeof<PaddingGen>;
            typeof<SizeGen>;
            typeof<SizingAxisGen>;
        ]
    }