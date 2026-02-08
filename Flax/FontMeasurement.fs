module Flax.FontMeasurement

type FontId = string

type SavedMeasurementId = {
    FontId: FontId;
    Text: string;
}

type FontDimensions = {
    Width: float32
    Height: float32
    MinWidth: float32
    MinHeight: float32
}

type FontMeasurementCache = Map<SavedMeasurementId, FontDimensions>

type FontState = {
    Cache: FontMeasurementCache
    Measure: FontId -> string -> FontDimensions
}

let fontDim width height =
    {
        Width = width;
        Height = height;
        MinWidth = width;
        MinHeight = height;
    }

let initFontState measureFont =
    {
        Cache = Map.empty
        Measure = measureFont
    }

let measureString state fontId text =
    let id = {
        FontId = fontId;
        Text = text;
    }

    let existing = 
        state.Cache
        |> Map.tryFind id
    
    match existing with
    | Some value -> (state, value)
    | None ->
        let dimensions = state.Measure fontId text
        let cache' =
            state.Cache
            |> Map.add id dimensions
        let state' = { state with Cache = cache' }
        (state', dimensions)

let buildLines limit spaceDim wordDims =
    match limit with
    | None ->
        let line = 
            wordDims
            |> List.fold (fun d dim ->
                { d with 
                    Width = dim.Width + d.Width
                    Height = max dim.Height d.Height
                }
            ) (fontDim 0f 0f)
        
        let finalWidth = line.Width + (spaceDim.Width * float32 (wordDims.Length - 1))
        { line with
            Width = finalWidth
            MinWidth = finalWidth
            MinHeight = line.Height
        }
    | Some l ->
        let (last, lines) =
            wordDims
            |> List.fold (fun (current, lines) dim ->
                let space = if current.Width > 0f then spaceDim.Width else 0f
                let lineWidth = current.Width + dim.Width + space
                match lineWidth with
                | lw when lw > l ->
                    (dim, current::lines)
                | _ ->
                    let lineHeight = max dim.Height current.Height 
                    let current' = 
                        { current with 
                            Width = lineWidth
                            Height = lineHeight
                        }
                    (current', lines)
            ) (fontDim 0f 0f, [])
        (last::lines)
        |> List.fold (fun final line ->
            let w = max final.Width line.Width
            let h = final.Height + line.Height
            { final with
                Width = w
                MinWidth = w
                Height = h
                MinHeight = h
            }
        ) (fontDim 0f 0f)

let measureFont state fontId (text: string) =
    
    let state', maxDim = measureString state fontId text

    let final, minWidth =
        text.Split(' ')
        |> List.ofArray
        |> List.fold (fun (s, maxWidth) word -> 
            let (s', dim) = measureString s fontId word
            (s', max maxWidth dim.Width)
        ) (state', 0f)

    state', { maxDim with MinWidth = minWidth }
    // let words = 
    //     text.Split(' ')
    //     |> List.ofArray
    
    // let state', spaceDim = measureString state fontId " "

    // let (finalState, wordDims) = 
    //     words
    //     |> List.fold (fun (s, dims) word ->
    //         let (s', dim) = measureString s fontId word
    //         (s', dim :: dims )
    //     ) (state', [])
    
    // let textDim = 
    //     wordDims
    //     |> List.rev
    //     |> buildLines None spaceDim
    
    // finalState, textDim
