[<AutoOpen>]
module Utils

open System.IO
open System

let getFilePath (day: int): string =
    let filename = $".\AdventOfCode2025\Inputs\Day{day}_input.txt"
    
    let rec loopDir (current: DirectoryInfo): string =
        let filepath = Path.Join [| current.FullName; filename |]
        if File.Exists filepath then
            filepath
        else
            if current.Parent <> null then
                loopDir current.Parent
            else
                raise (FileNotFoundException $"Can't find %s{filename}")
    
    Directory.GetCurrentDirectory()
    |> DirectoryInfo
    |> loopDir
    
    
type XyPair = { x: int64; y: int64 } with

    static member add (left: XyPair) (right: XyPair): XyPair =
        { x = left.x + right.x; y = left.y + right.y }

    static member addScalar (left: XyPair) (right: int64): XyPair =
        { x = left.x + right; y = left.y + right }

    static member zero = { x = 0; y = 0 }
    static member area (a: XyPair) (b: XyPair): int64 =
        let dx = (a.x - b.x) |> Math.Abs
        let dy = (a.y - b.y) |> Math.Abs
        dx * dy
        
    static member areaInclusive (a: XyPair) (b: XyPair): int64 =
        let dx = (a.x - b.x) |> Math.Abs
        let dy = (a.y - b.y) |> Math.Abs
        (dx + 1L) * (dy + 1L)
    static member inside (cornerA: XyPair) (cornerB: XyPair) (point: XyPair): bool =
        let left = min cornerA.x cornerB.x
        let right = max cornerA.x cornerB.x
        let top = min cornerA.y cornerB.y
        let bottom = max cornerA.y cornerB.y
        point.x > left && point.x < right && point.y > top && point.y < bottom

type Xyz = { x: int64; y: int64; z: int64 } with
    
    static member add (left: Xyz) (right: Xyz): Xyz =
        {
            x = left.x + right.x
            y = left.y + right.y
            z = left.z + right.z
        }
    
    static member sub (left: Xyz) (right: Xyz): Xyz =
        {
            x = left.x - right.x
            y = left.y - right.y
            z = left.z - right.z
        }
        
    static member mul (left: Xyz) (right: Xyz): Xyz =
        {
            x = left.x * right.x
            y = left.y * right.y
            z = left.z * right.z
        }
        
    static member distance (left: Xyz) (right: Xyz): double =
        let diff = Xyz.sub left right
        let diffSquared = Xyz.mul diff diff
        let distSquared = diffSquared.x + diffSquared.y + diffSquared.z
        Math.Sqrt(double distSquared)
    
    static member zero = { x = 0; y = 0; z = 0 }
    
    
let rec each (remaining: 'a list): ('a * 'a list) list =
    match remaining with
    | head :: tail -> (head, tail) :: each tail
    | [] -> []

let combinations (count: int) (lst: 'a list): 'a list list =    
    let rec loop (iter: int) (acc: 'a list) (remaining: 'a list): 'a list list =
        if iter = count then [ acc ] else
        if List.isEmpty remaining then [] else
        each remaining
        |> List.collect (fun (head, tail) ->
            loop (iter + 1) (head :: acc) tail)

    loop 0 [] lst
    |> List.filter (fun ls -> (List.length ls) = count)