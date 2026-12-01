module Day1

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day1.txt")

let values = input |> Array.map Int32.Parse

let sortedByFrequency =
    values
    |> Array.countBy id
    |> Array.sortByDescending snd
    |> Array.map fst

let part1() =
    let threeMost =
        sortedByFrequency
        |> Array.take 3
    
    let product = threeMost.[0] * threeMost.[1] * threeMost.[2]

    printfn "Product: %i" product

let part2() =
    let threeLeast =
        sortedByFrequency
        |> Array.rev
        |> Array.take 3
    
    let product = threeLeast.[0] * threeLeast.[1] * threeLeast.[2]

    printfn "Product: %i" product
