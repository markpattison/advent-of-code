module Day2

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day2.txt")

let chars = input.[0].ToCharArray()

let pos (c: char) =
    match c with
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> failwith "unexpected"

let distance (charArr: char[]) =
    let mutable position = 0
    for i in 0 .. charArr.Length - 1 do
        let c = charArr.[i]
        let currChar = position % 6
        let nextChar = pos c
        let toMove = if nextChar > currChar then nextChar - currChar else 6 + nextChar - currChar
        position <- position + toMove
    position

let part1() =
    let dist = distance chars
    
    printfn "Distance: %i" dist

let part2() =
    let map (c: char) =
        match c with
        | 'r' -> 5
        | 'o' -> 0
        | 'y' -> 1
        | 'g' -> 2
        | 'b' -> 3
        | 'v' -> 4
        | _ -> failwith "unexpected"
    
    let rearranged =
        chars
        |> Array.map (fun c -> (c, map c))
        |> Array.sortByDescending snd
        |> Array.map fst
    
    let dist = distance rearranged
    
    printfn "Distance: %i" dist