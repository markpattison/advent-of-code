module Day4

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day4.txt")

let coloursAtPositionMultiplesMatch (target: string) length offset =
    let numRequiredColours =
        Seq.initInfinite (fun n -> offset + n * length)
        |> Seq.takeWhile (fun i -> i <= target.Length - 1)
        |> Seq.map (fun i -> target.[i])
        |> Seq.filter (fun c -> c <> '?')
        |> Seq.distinct
        |> Seq.length
    
    numRequiredColours <= 1

let canMatchWithLength target length =
    let allOffsetsMatch =
        seq { 0 .. length - 1 }
        |> Seq.forall (coloursAtPositionMultiplesMatch target length)
    
    allOffsetsMatch

let shortestMatch target =
    Seq.initInfinite (fun n -> n + 1)
    |> Seq.filter (canMatchWithLength target)
    |> Seq.head

let part1() =
    let totalInstructions = input |> Array.sumBy shortestMatch

    printfn "Total instructions: %i" totalInstructions

let part2() =
    let longBarcode = String.concat "" input

    let totalInstructions = shortestMatch longBarcode

    printfn "Total instructions: %i" totalInstructions
