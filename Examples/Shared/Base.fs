module Flax.Renderers.Test.Base

open Flax.ColorModule
open Flax.Helpers
open Flax.Attributes.Models
open Flax.Attributes.Setup
open Flax.ElementBuilder

type ModalState
    = Open
    | Closed

type Model =
    {
        SquareColor: string
        ColumnTwoColor: string
        ModalState: ModalState
        Hover: string list
        Position: string
    }

type Message
    = ChangeSquareColor
    | ChangeColumnTwoColor
    | Hover of string
    | ExitHover of string
    | OpenModal
    | CloseModal
    | SetPosition of string

let init () = 
    { 
        SquareColor = "white";
        ColumnTwoColor = "red";
        ModalState = Closed;
        Hover = [];
        Position = "";
    }

let onHover dispatch boundingBox pointerState =
    dispatch ()

let handleClick dispatch _ _ =
    dispatch ()
    Passthrough

let captureClick dispatch _ _ =
    dispatch ()
    Capture

let viewModal dispatch =
    [
        flax "modal overlay" [
                attrs.size {
                    Width (percent 1f)
                    Height (percent 1f)
                }
                attrs.backgroundColor <| Colors.Custom 20 20 20 100
                attrs.attachTo Root
                attrs.captureMode Capture
                attrs.onClick LeftButton Clicked <| handleClick (dispatch CloseModal)
            ] {}
        flax "modal body" [
            attrs.backgroundColor Colors.Pink
            attrs.size { 
                Width (fixedSize 250f)
                Height (fixedSize 250f)
            }
            attrs.offset <| vec 75f 25f
            attrs.attachTo Root
            attrs.captureMode Capture
            attrs.ZIndex 2s
        ] {
            flaxText [
                txt.fontColor Colors.White
            ] "Modal Text Test"
        }
    ]

let buildFlax model (dispatch: Message -> unit -> unit ) =
    let sq =
        match model.SquareColor with
        | "white" -> Colors.White
        | "blue" -> Colors.Blue
        | _ -> Colors.White
    
    let columnTwoColor =
        match model.ColumnTwoColor with
        | "red" -> Colors.Red
        | "pink" -> Colors.Pink
        | _ -> Colors.White
    
    flax "background" [
        attrs.backgroundColor Colors.Gray
        attrs.pad {
            All 10us
        }
        attrs.gap 10us
    ] {
        flax "blue" [ 
            attrs.backgroundColor Colors.Blue; 
            attrs.pad {
                All 10us
            }
            attrs.gap 5us
            attrs.size { 
                Width (fixedSize 200f)
                Height (fixedSize 200f)
            }
            attrs.alignY CenterY
            attrs.alignX Right
            attrs.onClick LeftButton Held (fun box pointer ->
                let position = sprintf "%f, %f" pointer.Position.X pointer.Position.Y
                dispatch (SetPosition position) ()
                Passthrough
            )
        ] {
            flaxText [
                txt.fontColor Colors.White
            ] "Here is some text in a fixed sized box! lots of text, lots of text, lots of text"
            flaxText [
                txt.fontColor Colors.White
            ] "more text more text, here is a bunch more text"
            flax "red" [
                attrs.backgroundColor Colors.Red;
                attrs.size { 
                    Width (fixedSize 20f)
                    Height (fixedSize 20f)
                }
            ]
            flaxA [
                attrs.size { Width (fixedSize 20f); Height (fixedSize 20f) }
                attrs.backgroundColor Colors.Black
                attrs.border { All 1us; Color Colors.White; }
                attrs.cornerRadius { All 2f; }
                attrs.attachTo Parent
                attrs.attachPointElement LeftTop
                attrs.attachPointTarget LeftTop
                attrs.offset <| vec 100.8f 10f
            ]
        }
        flax "columnTwo" [ 
            attrs.backgroundColor columnTwoColor
            attrs.direction TopToBottom
            attrs.pad { All 10us }
            attrs.gap 10us
            attrs.alignX CenterX
            attrs.onClick LeftButton Clicked <| handleClick (dispatch ChangeColumnTwoColor)
            (if List.contains "red" model.Hover then 
                attrs.size { 
                    Width (fixedSize 250f) 
                    Height (fixedSize 400f) 
                } 
            else 
                attrs.size { 
                    Width (fixedSize 200f) 
                    Height (fixedSize 400f) 
                }
            )
            attrs.onHover <| onHover (dispatch <| Hover "red")
            attrs.onExit <| onHover (dispatch <| ExitHover "red")
        ] {
            flax "squareOne" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.cornerRadius {
                    TopLeft 15f
                }
                yield! (
                    if List.contains "pink" model.Hover then 
                        [
                            attrs.backgroundColor Colors.Pink;
                            attrs.size { 
                                Width (fixedSize 75f)
                                Height (fixedSize 75f)
                            }
                        ] 
                    else []
                    )
                attrs.onHover <| onHover (dispatch <| Hover "pink")
                attrs.onExit <| onHover (dispatch <| ExitHover "pink")
            ]
            flax "squareTwo" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 75f)
                    Height (fixedSize 75f)
                }
                attrs.cornerRadius {
                    TopLeft 15f
                    TopRight 5f
                    BottomLeft 8f
                    BottomRight 10f
                }
            ]
            flax "squareThree" [ 
                attrs.backgroundColor sq; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.onClick LeftButton Clicked <| captureClick (dispatch ChangeSquareColor)
                attrs.border {
                    Color Colors.Black
                    All 3us
                }
                attrs.cornerRadius {
                    All 5f
                }
            ]
            flax "squareFour" [ 
                attrs.backgroundColor Colors.White; 
                attrs.size { 
                    Width (fixedSize 50f)
                    Height (fixedSize 50f)
                }
                attrs.border {
                    Color Colors.Black
                    Left 1us
                    Top 2us
                    Right 3us
                    Bottom 4us
                }
                match model.ModalState with
                | Closed ->
                    attrs.onClick LeftButton Clicked <| captureClick (dispatch OpenModal)
                | Open ->
                    attrs.onClick LeftButton Clicked <| captureClick (dispatch CloseModal)
            ]
            flaxText [
                txt.fontColor Colors.White
            ] "some text"
            flaxImage [
                img.imageSize 50f 50f
            ] "bird"
        }

        flax "text column" [
            attrs.direction TopToBottom
        ] {
            flaxA [
                attrs.pad { Bottom 5us }
            ] {
                flaxText [
                    txt.fontColor Colors.White
                ] "Hello World! moremoremoretexttexttext extra text more text more text, more text, hello"
            }

            flaxText [
                txt.fontColor Colors.White
                txt.wrap noWrap
            ] "newlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\nnewlines\n"

            flaxText [
                txt.fontColor Colors.White
                txt.wrap noWrap
            ] "nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap nowrap"

            flaxText [
                txt.fontColor Colors.White
            ] <| sprintf "Modal State: %O" model.ModalState

            flaxText [
                txt.fontColor Colors.White
            ] <| sprintf "Position: %s" model.Position

            flaxText [
                txt.fontColor Colors.White
            ] "check space issues:"

            flaxText [
                txt.fontColor Colors.White
            ] "   starts with three spaces"

            flaxText [
                txt.fontColor Colors.White
            ] " starts with one space"

            flaxText [
                txt.fontColor Colors.White
            ] "no space"
            flax "floating parent" [
                attrs.backgroundColor Colors.Blue
            ]
                {
                    flaxText [txt.fontColor Colors.White] "Check"
                    flax "floating" [
                        attrs.backgroundColor Colors.Pink
                        attrs.attachTo Parent
                        attrs.attachPointTarget LeftBottom
                        attrs.attachPointElement LeftTop
                        attrs.direction TopToBottom
                        attrs.pad { All 5us }
                        attrs.gap 5us
                    ] {
                        flaxText [txt.fontColor Colors.White] "One"
                    }
                }
        }

        match model.ModalState with
        | Closed -> empty
        | Open ->
            yield! viewModal dispatch
    }

let handleMessage state message =
    match message with
    |  ChangeColumnTwoColor ->
        let columnColor = 
            match state.ColumnTwoColor with
            | "red" -> "pink"
            | "pink" -> "red"
            | _ -> "red"
        { state with ColumnTwoColor = columnColor }
    | ChangeSquareColor ->
        match state.SquareColor with
        | "white" -> { state with SquareColor = "blue" }
        | "blue" -> { state with SquareColor = "white" }
        | _ -> { state with SquareColor = "white" } 
    | OpenModal ->
        { state with ModalState = Open }
    | CloseModal ->
        { state with ModalState = Closed; Hover = [] }
    | Hover name ->
        { state with Hover = name :: state.Hover }
    | ExitHover name ->
        let hover' =
            state.Hover 
            |> List.where (fun h -> h <> name)
        { state with Hover = hover' }
    | SetPosition position ->
        { state with Position = position }