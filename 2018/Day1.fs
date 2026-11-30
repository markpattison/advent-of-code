module Day1

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day1.txt")

let values = input |> Array.map Int32.Parse

let part1() =
    let sum = Array.sum values

    printfn "Frequency: %i" sum

let part2() =
    let mutable found = Set.empty
    let mutable frequency = 0

    let changes = seq { while true do yield! values }

    let firstRepeatOpt =
        changes
        |> Seq.tryPick (fun n ->
            frequency <- frequency + n
            if Set.contains frequency found then
                Some frequency
            else
                found <- Set.add frequency found
                None)
    
    let firstRepeat =
        match firstRepeatOpt with
        | Some n -> n
        | None -> failwith "unexpected"
    
    printfn "First repeat: %i" firstRepeat
