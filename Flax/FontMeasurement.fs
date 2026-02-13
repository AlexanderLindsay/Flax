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

let splitTextIntoWords (text: string) =
    text.Split(' ')
    |> List.ofArray

let measureFont state fontId text =
    
    let state', maxDim = measureString state fontId text

    let final, minWidth =
        text
        |> splitTextIntoWords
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

let wrapText state fontId text width =
    let lines, last =
        text
        |> splitTextIntoWords
        |> List.fold (fun (lines, (current: string)) word ->
            match current.Length with
            | 0 -> (lines, word)
            | _ ->
                let combined = current + " " + word
                let (_, size) = measureString state fontId combined
                match size.Width with
                | w when w <= width -> (lines, combined)
                | _ -> (current :: lines, word)
        ) ([], "")
    let wrapped = 
        last :: lines
        |> List.rev
        |> (fun l -> System.String.Join("\n", l))
    let _, dim = measureString state fontId wrapped
    dim.Height, wrapped