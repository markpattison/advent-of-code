module Day5

open System
open System.IO

// not actually used
let input =
    File.ReadAllLines(@"input\day5.txt")

type Button =
    | N of int
    | Bksp
    | Times of int
    | Divide of int
    | Oct
    | Replace of int * int

let buttons =
    [
        N 9
        Bksp
        Times 9
        Divide 2
        Times 5
        Oct
        Replace (1, 9)
        Replace (0, 2)
        N 3
    ]

let press button state =
    match button with
    | N n -> state * 10 + n
    | Bksp -> state / 10
    | Times n -> state * n
    | Divide n -> state / n
    | Oct -> Convert.ToString(state, 8) |> Int32.Parse
    | Replace (a, b) -> state.ToString().Replace(a.ToString(), b.ToString()) |> Int32.Parse

let part1() =
    let allPossible =
        seq { for b1 in buttons do
                for b2 in buttons do
                    for b3 in buttons do
                        yield 0 |> press b1 |> press b2 |> press b3 }
        |> Seq.distinct
    
    let sum = Seq.sum allPossible

    printfn "Sum: %i" sum

let part2() =
    let press2 button state =
        let interim = press button state
        if interim >= 10000 then state else interim
    
    let update reached =
        seq { for state in reached do
                for b in buttons do
                    yield press2 b state }
        |> Seq.distinct
        |> Seq.toList
    
    let mutable oldReachable = []
    let mutable reachable = [ 0 ]
    
    while List.length reachable > List.length oldReachable do
        oldReachable <- reachable
        reachable <- update reachable
    
    let sum = Seq.sum reachable

    printfn "Sum: %i" sum
