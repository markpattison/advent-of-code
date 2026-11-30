module Day2

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day2.txt")

let part1() =
    let charCounts (s: string) =
        s.ToCharArray()
        |> Array.countBy id
    
    let allCharCounts = input |> Array.map charCounts

    let exactlyTwo = allCharCounts |> Array.filter (Array.exists (fun (_, n) -> n = 2)) |> Array.length
    let exactlyThree = allCharCounts |> Array.filter (Array.exists (fun (_, n) -> n = 3)) |> Array.length

    let checksum = exactlyTwo * exactlyThree

    printfn "Checksum: %i" checksum

let part2() =
    let allPairs =
        Seq.allPairs input input
        |> Seq.filter (fun (a, b) -> a <> b)
    
    let differByOne (a: string, b: string) =
        let diffs =
            seq { for i in 0 .. a.Length - 1 do
                    if a.[i] <> b.[i] then i }
        if Seq.length diffs = 1 then
            Some (a.Remove(Seq.head diffs, 1))
        else
            None
    
    let commonOpt = Seq.tryPick differByOne allPairs

    let common =
        match commonOpt with
        | Some a -> a
        | None -> failwith "unexpected"
    
    printfn "Common letters: %s" common
