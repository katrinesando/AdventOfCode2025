module Day5

open System.IO

type Range = { start: int64; stop: int64 } with
    
    static member contains (range: Range) (value: int64): bool =
        value >= range.start && value <= range.stop

    static member length (range: Range): int64 =
        range.stop - range.start + 1L
        
    static member neighbours (first: Range) (second: Range) : bool =
        first.stop = (second.start - 1L) || second.stop = (first.start - 1L)
    
    static member overlaps (first: Range) (second: Range): bool =
        (first.start >= second.start && first.start <= second.stop)
        || (second.start >= first.start && second.start <= first.stop)
        
    static member combine (first: Range) (second: Range): Range option =
        if Range.overlaps first second || Range.neighbours first second
        then Some { start = (min first.start second.start); stop = (max first.stop second.stop) }
        else None

    static member rangeCompare (left: Range) (right: Range): int =
        left.start.CompareTo right.start
        
    static member reduce (ranges: Range list): Range list =
        let rec loop (current: Range list): Range list =
            let initialLength = List.length current
            
            let rec recurse (remaining: Range list): Range list =
                match remaining with
                | a :: b :: tail ->
                    match Range.combine a b with
                    | Some c -> c :: recurse tail
                    | None -> a :: recurse (b :: tail)
                | _ -> remaining
                
            let reduced = current |> List.sortWith Range.rangeCompare |> recurse

            if List.length reduced = initialLength
            then reduced
            else loop reduced
        loop ranges
let read (): string list * string list =
    let lines = Utils.getFilePath 5 |> File.ReadAllLines |> List.ofArray
    let rec loop (acc: string list) (remaining: string list): string list * string list =
        match remaining with
        | "" :: tail -> (List.rev acc), tail
        | head :: tail -> loop (head :: acc) tail
        | [] -> ([], [])
    loop [] lines
    
let parseRanges (lines: string list): Range list =
    lines
    |> List.map (fun line ->
        match line.Split '-' with
        | [| start; stop |] -> Some { start = int64 start; stop = int64 stop }
        | _ -> None)
    |> List.choose id

let parseIds (lines: string list): int64 list =
    lines |> List.map int64

let rec isFresh (ranges: Range list) (ingredient: int64): bool =
    match ranges with
    | head :: tail ->
        if Range.contains head ingredient
        then true
        else isFresh tail ingredient
    | [] -> false

let partOne (ranges: Range list) (ids: int64 list): int =
    ids
    |> List.filter (isFresh ranges)
    |> List.length
    
let partTwo (ranges: Range list): int64 =
    ranges
    |> Range.reduce
    |> List.map Range.length
    |> List.sum

let run () =
    let (rangeInput, idInput) = read()
    let ranges = parseRanges rangeInput
    let ids = parseIds idInput
    printfn $"Part 1: %i{partOne ranges ids}"
    printfn $"Part 2: %i{partTwo ranges}"