module Day1

open System
open System.IO
let input_string = File.ReadAllLines("Day1_input.txt")

type Rotation =
    | Left of int
    | Right of int

let parse_input (input: string array) =
    input
    |> Array.filter (fun line -> line.Length > 0)
    |> Array.map (fun line ->
        if line.StartsWith "L" then Left (int (line.Trim('L')))
        else Right (int (line.Trim('R'))))

let input = parse_input input_string

let part1 (input: Rotation array) =
    input |> Array.fold (fun (sum, state) rotation ->
        let new_state =
            match rotation with
            | Left l -> (state - l) % 100
            | Right r -> (state + r) % 100
        if new_state = 0 then (sum + 1, new_state) else (sum, new_state)
    ) (0, 50)
    |> fst

printfn "%A" (part1 input)

let part2 (input: Rotation array) =
    input |> Array.fold (fun (sum, state) rotation ->
        let new_state =
            match rotation with
            | Left l -> state - l
            | Right r -> state + r
        if new_state = 0 then (sum + 1, new_state)
        elif new_state * state < 0 then (Math.Abs(new_state) / 100 + 1 + sum, new_state % 100)
        else (Math.Abs(new_state) / 100 + sum, new_state % 100)
    ) (0, 50)
    |> fst

printfn "%A" (part2 input)

