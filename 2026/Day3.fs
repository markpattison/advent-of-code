module Day3

open System
open System.IO

let input =
    File.ReadAllLines(@"input\day3.txt")

let sizeX = input.[0].Length
let sizeY = input.Length

let trees =
    Array2D.init sizeX sizeY (fun x y -> input.[y].[x] = '#')

let part1() =
    let mutable squares = 0

    for x in 0 .. sizeX - 2 do
        for y in 0 .. sizeY - 2 do
            if trees.[x, y] then
                let maxSizex = sizeX - 1 - x
                let maxSizeY = sizeY - 1 - y
                let maxSize = min maxSizex maxSizeY
                for d in 1 .. maxSize do
                    if trees.[x + d, y] && trees.[x, y + d] && trees.[x + d, y + d] then squares <- squares + 1
    
    printfn "Squares: %i" squares

let part2() =
    let mutable squares = 0

    let safeTrees x y =
        if x >= 0 && x <= sizeX - 1 && y >= 0 && y <= sizeY - 1 then trees.[x, y] else false

    for x in 0 .. sizeX - 2 do
        for y in 0 .. sizeY - 2 do
            if trees.[x, y] then
                let maxSizex = sizeX - 1 - x
                let maxSizeY = sizeY - 1 - y
                for dx in 1 .. maxSizex do
                    for dy in 0 .. maxSizeY do
                        if safeTrees (x + dx) (y + dy) && safeTrees (x + dx - dy) (y + dy + dx) && safeTrees (x - dy) (y + dx) then
                            squares <- squares + 1
    
    printfn "Squares: %i" squares
