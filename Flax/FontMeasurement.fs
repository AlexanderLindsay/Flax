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

type WrapMode
    = NoWrap
    | Words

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

let addWord (word: char array) lst =
    match word with
    | [||] -> lst
    | _ -> lst @ [System.String word]

let addToWord accum word c =
    let word' =
        [|c|]
        |> Array.append word
    accum, word'

let addSpace accum word =
    let accum' =
        accum
        |> addWord word
        |> addWord [|' '|]
    accum', [||]

let splitTextIntoWords (text: string) =
    let words, inProgress = 
        text
        |> List.ofSeq
        |> List.fold (fun (accum, word) c ->
            match c with
            | ' ' ->
                addSpace accum word
            | _ ->
                addToWord accum word c
        ) ([],[||])

    words
    |> addWord inProgress

let splitTextIntoLines (text: string) =
    text.Split("\n")
    |> List.ofArray

let findMinimumWidth state fontId parts =
    parts
    |> List.fold (fun (s, maxWidth) word -> 
        let (s', dim) = measureString s fontId word
        (s', max maxWidth dim.Width)
    ) (state, 0f)

let measureFont state fontId wrapMode text =
    
    let state', maxDim = measureString state fontId text

    match wrapMode with
    | NoWrap ->
        state', maxDim
    | Words ->
        let final, minWidth =
            text
            |> splitTextIntoWords
            |> findMinimumWidth state' fontId

        state', { maxDim with MinWidth = minWidth }

let wrapText state fontId text width =
    let state' ,lines, last =
        text
        |> splitTextIntoWords
        |> List.fold (fun (st, lines, (current: string)) word ->
            match current.Length with
            | 0 -> (st, lines, word)
            | _ ->
                let combined = current + word
                let (st', size) = measureString st fontId combined
                match size.Width with
                | w when w <= width -> (st', lines, combined)
                | _ -> (st', current :: lines, word)
        ) (state, [], "")
    let wrapped = 
        last :: lines
        |> List.rev
        |> (fun l -> System.String.Join("\n", l))
    let final, dim = measureString state' fontId wrapped
    final, dim.Height, wrapped