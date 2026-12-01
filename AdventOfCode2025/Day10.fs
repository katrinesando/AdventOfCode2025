module Day10

open System
open System.IO
open System.Text.RegularExpressions
open Microsoft.Z3

type Machine = {
    indicatorLights: int
    buttons: int list
    joltages: int list
}

let machinePattern = Regex(@"^\[([.#]+)\] (.*) \{([\d,]+)\}$", RegexOptions.Compiled)

let read() =
    getFilePath 10
    |> File.ReadAllLines
    |> List.ofArray

let rec parseInt (bits: int list): int =
    match bits with
    | head :: tail -> (1 <<< head) ^^^ (parseInt tail)
    | [] -> 0
    
let parseIndicators (indicators: string): int =
    List.ofSeq indicators
    |> List.mapi (fun i c ->
        if c = '#' then Some i else None)
    |> List.choose id
    |> parseInt
    
let isNumeric (c: char): bool = c >= '0' && c <= '9'

let asString (chars: char list): string =
    chars |> Array.ofList |> String
    
let parseButtons (buttons: string): int list =
    buttons.Split ' '
    |> List.ofArray
    |> List.map (fun group ->
        group.Split ','
        |> Array.map List.ofSeq
        |> Array.map (List.filter isNumeric)
        |> Array.map asString
        |> Array.map int
        |> List.ofArray
        |> parseInt)
    
let parseJoltages (joltages: string): int list =
    joltages.Split ','
    |> Array.map List.ofSeq
    |> Array.map (List.filter isNumeric)
    |> Array.map asString
    |> Array.map int
    |> List.ofArray

let parseLine (line: string): Machine option =
    let matches = machinePattern.Match line
    let groups = matches.Groups |> List.ofSeq
    match groups with
    | _ :: indicators :: buttons :: joltages :: _ ->
        Some {
            indicatorLights = parseIndicators indicators.Value
            buttons = parseButtons buttons.Value
            joltages = parseJoltages joltages.Value
        }
    | _ -> None

let parse (lines: string list): Machine list =
    lines |> List.map parseLine |> List.choose id

let optimiseMachine (machine: Machine): int list =
    let limit = List.length machine.buttons
    
    let rec loop (iter: int): int * int list =
        if (iter > limit) then (0, []) else
        
        let coms =
            machine.buttons
            |> combinations iter
        
        let results =
            coms
            |> List.map (fun buttons ->
                let lights = buttons |> List.reduce (^^^)
                (lights, buttons))
        
        let solutions =
            results
            |> List.filter (fun (lights, _) ->
                lights = machine.indicatorLights)
        
        if not (List.isEmpty solutions) then
            List.head solutions
        else
            loop (iter + 1)
            
    loop 1 |> snd
    
let optimiseJoltages (machine: Machine): int =
    let context = new Context()
    let optimiser = context.MkOptimize()
    
    let zero = context.MkInt(0)
    
    let variables =
        machine.buttons
        |> Array.ofList
        |> Array.mapi (fun i _ -> context.MkIntConst($"x{i}"))
        
    for variable in variables do
        optimiser.Add (context.MkGe (variable, zero))
        
    // adding upper bounds takes the execution time from ~600ms to ~2mins
    // let upperBounds =
    //     machine.buttons
    //     |> Array.ofList
    //     |> Array.map (fun buttons ->
    //         Array.zip buttons machine.joltages
    //         |> Array.filter (fun (b, _) -> b = 1)
    //         |> Array.map snd
    //         |> Array.min)
    //
    // for i in 0..(variables.Length - 1) do
    //     let variable = variables[i]
    //     let upperBound = context.MkInt(upperBounds[i])
    //     optimiser.Add (context.MkLe (variable, upperBound))
        
    for j in 0..(machine.joltages.Length - 1) do
        let joltage = context.MkInt(machine.joltages[j])
        let buttonIndexes =
            machine.buttons
            |> Array.ofList
            |> Array.mapi (fun i buttons -> (i, buttons))
            |> Array.filter (fun (_, buttons) -> buttons = 1)
            |> Array.map fst
        let joltageVariables =
            buttonIndexes
            |> Array.map (fun index -> variables[index] :> ArithExpr)
    
        optimiser.Add (context.MkEq(context.MkAdd joltageVariables, joltage))
        
    let allVariables =
        variables
        |> Array.map (fun expr -> expr :> ArithExpr)
        
    optimiser.MkMinimize(context.MkAdd allVariables) |> ignore
        
    if optimiser.Check() = Status.SATISFIABLE then
        let model = optimiser.Model
        let presses =
            model.Decls
            |> Array.sortBy (fun s -> s.Name.ToString())
            |> Array.map (fun decl ->
                (model.ConstInterp decl).ToString() |> int)
        Array.sum presses
    else
        0
let partOne (machines: Machine list): int =
    machines
    |> List.map optimiseMachine
    |> List.map List.length
    |> List.sum

let partTwo (machines: Machine list): int =
    machines
    |> List.map optimiseJoltages
    |> List.sum
    
let run () =
    let input = read() |> parse
    printfn $"Part 1: {partOne input}"
    printfn $"Part 2: {partTwo input}"

