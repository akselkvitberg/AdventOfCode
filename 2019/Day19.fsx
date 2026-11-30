#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 19
input

// %%

let isPulled program x y =
    match execute [x;y] program with
    | [0L] -> false
    | _ -> true

let part1 input =
    let program = parse input
    
    [
     for x in 0..49 do
     for y in 0..49 do
         isPulled program x y
    ]
    |> List.filter id
    |> List.length

part1 input

// %%

let rec getLowerLeft program x y =
    if isPulled program x y then x,y
    else getLowerLeft program (x+1L) y

let rec isUpperRightEdgePulling program (x,y) =
    let y = y - 99L
    let x = x + 99L
    isPulled program x y 

let rec getSolution program x y =
    let x,y as lowerLeft = getLowerLeft program x y
    if isUpperRightEdgePulling program lowerLeft then x, y - 99L
    else getSolution program x (y + 1L)
    
// %%

let part2 input =
    let program = parse input
    let (x,y) = getSolution program 0L 100L
    x * 10000L + y |> string

part2 input
