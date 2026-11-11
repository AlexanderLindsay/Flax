module FlaxElmish.Program

open Elmish
open Raylib_cs
open Flax.Renderers.Raylib
open Flax.Attributes.Models
open Flax.Attributes.Setup
open Flax.ColorModule
open Flax.ElementBuilder
open Flax.ElementContext
open Flax.FontMeasurement

type FlaxElmishItem =
    | ViewItem of FlaxElmishView
    | UpdateItem of FlaxElmishUpdate
and FlaxElmishView =
    | Element of Node
    | DebugElement of Node
and FlaxElmishUpdate =
    {
        Check: unit -> bool
        Update: unit -> unit
    }

type Model =
    {
        Name: string
        ShowDebug: bool
    }

type Msg =
    | NoMessage
    | ToggleShowDebug
    | Quit

type FlaxElmishState =
    {
        Views: FlaxElmishView list
        Updates: FlaxElmishUpdate list
        ShowDebug: bool
    }
type FlaxElmishMessage
    = SetViewInfo of FlaxElmishView list
    | SetUpdateInfo of FlaxElmishUpdate list
    | GetViews of AsyncReplyChannel<FlaxElmishView list>
    | GetUpdates of AsyncReplyChannel<FlaxElmishUpdate list>
    | GetShowDebug of AsyncReplyChannel<bool>

type FlaxElmishAgent () =
    static let initFlaxElmish () =
        {
            Views = []
            Updates = []
            ShowDebug = false
        }

    static let updateFlaxElmish state msg =
        match msg with
        | SetViewInfo views -> 
            { state with Views = views }
        | SetUpdateInfo updates ->
            { state with Updates = updates }
        | GetViews channel ->
            channel.Reply state.Views
            state
        | GetUpdates channel ->
            channel.Reply state.Updates
            state
        | GetShowDebug channel ->
            channel.Reply state.ShowDebug
            state

    let agent = MailboxProcessor.Start(fun inbox ->

        let rec messageLoop state = async {
            let! msg = inbox.Receive()

            let state' = updateFlaxElmish state msg

            return! messageLoop state'
        }

        initFlaxElmish ()
        |> messageLoop 
    )

    member _.SetViews views = 
        agent.Post <| SetViewInfo views

    member _.SetUpdates updates = 
        agent.Post <| SetUpdateInfo updates
    
    member _.GetViews () =
        agent.PostAndReply ((fun channel -> GetViews channel), -1)

    member _.GetUpdates () =
        agent.PostAndReply ((fun channel -> GetUpdates channel), -1)
    
    member _.GetShowDebug () =
        agent.PostAndReply ((fun channel -> GetShowDebug channel), -1)

let setupFlax width height =
    let defaultFont = bundleFont (Raylib.GetFontDefault()) 10f 1f
    let storedFonts = 
        buildFontStore defaultFont
        |> storeFont "default" defaultFont
    
    let defaultImage = Raylib.LoadTexture("./images/purple checkers board.png")
    let birdImage = Raylib.LoadTexture("./images/bird.png")
    let storedImages =
        defaultImage
        |> bundleImage
        |> buildImageStore
        |> storeImage "bird" (bundleImage birdImage)

    let currentPointerState = buildPointerState None

    let ec = ElementContext ((fun fontId s -> 
        let font = getFont fontId storedFonts
        let dim = Raylib.MeasureTextEx(font.Font, s, font.Size, font.Spacing)
        fontDim dim.X dim.Y
    ), currentPointerState, float32 width, float32 height)

    ec, storedFonts, storedImages

let setupRaylib width height (title: string) =
    Raylib.InitWindow (width, height, title)

let init () =
    { 
        Name = "Hello World!";
        ShowDebug = false;
    }, Cmd.none

let update msg (model: Model) =
    match msg with
    | NoMessage -> model, Cmd.none
    | ToggleShowDebug -> { model with ShowDebug = not model.ShowDebug }, Cmd.none
    | Quit -> model, Cmd.none

let onKeyPress key dispatch =
    {
        Check = (fun () ->
            Raylib.IsKeyPressed key
            |> fromCBool
        )
        Update = (fun () ->
            dispatch ()
        )
    }
    |> UpdateItem

let show (model: Model) element =
    match model.ShowDebug with
    | false -> ViewItem <| Element element
    | true -> ViewItem <| DebugElement element

let view model (dispatch: Dispatch<Msg>) =
    let flaxElements =
        flaxA [
            attrs.backgroundColor Colors.Red
            attrs.pad { All 5us }
        ] {
            flaxText [
                txt.fontColor Colors.Black
            ] model.Name
        }
    
    [
        show model flaxElements
        onKeyPress KeyboardKey.D (fun () -> dispatch ToggleShowDebug)
        onKeyPress KeyboardKey.Escape (fun () -> dispatch Quit)
    ]

let loop (fea: FlaxElmishAgent) updateMouse render =
    let mutable shouldLoop = true

    while shouldLoop do
        Raylib.BeginDrawing ()
        Raylib.ClearBackground (Color.White)

        updateMouse ()

        fea.GetUpdates()
        |> List.iter (fun update ->
            if update.Check () then update.Update ()
        )

        let shouldClose =
            Raylib.WindowShouldClose ()
            |> fromCBool
        
        match shouldClose with
        | false -> ()
        | true ->
            shouldLoop <- false

        fea.GetViews ()
        |> List.iter (fun v -> 
            match v with
            | Element e ->
                e
                |> render (0f, 0f) false
            | DebugElement e ->
                e
                |> render (0f, 0f) true
        )

        Raylib.EndDrawing ()

let unloadImages images =
    images.DefaultValue :: List.ofSeq images.Values.Values
    |> List.iter (fun image ->
        Raylib.UnloadTexture(image.Texture)
    )

let exit () =
    Raylib.CloseWindow ()

[<EntryPoint>]
let main args =
    let width = 1000
    let height = 800
    let title = "Hello World"

    setupRaylib width height title

    let fea = new FlaxElmishAgent ()

    let ec, fonts, images = setupFlax width height

    let onExit _ =
        unloadImages images
        exit ()

    let program = Program.mkProgram init update view
    program
    |> Program.withSetState (fun model dispatch ->
        let viewResults = (Program.view program) model dispatch

        let views, updates =
            viewResults
            |> List.fold (fun (v,u) vr ->
                match vr with
                | ViewItem vi -> (vi::v, u)
                | UpdateItem ui -> (v, ui :: u)
            ) ([],[])

        fea.SetViews views
        fea.SetUpdates updates
    )
    |> Program.withTermination (function | Quit -> true | _ -> false) onExit
    |> Program.run

    let render loc debug node =
        node
        |> build ec loc debug
        |> List.iter (renderFlax fonts images)
    
    let updateMouse () =
        let previousPointerState = 
            //TODO: move all the pointer state updates into the EC (?)
            ec.GetPointerState ()
            |> Some
        let currentPointerState = buildPointerState previousPointerState
        ec.SetPointerState currentPointerState

    loop fea updateMouse render
    0
