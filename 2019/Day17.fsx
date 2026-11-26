#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 17
let example = GetExample 17 1
example

// %%
let renderCamera instructions =
    instructions
    |> execute []
    |> List.map char
    |> System.String.Concat

parse input |> renderCamera

// %%
let scaffoldFrom view =
    ToGrid view
    |> Seq.choose (fun (pos, c) ->
        match c with
        | '#' | '^' | 'v' | '<' | '>' -> Some pos
        | _ -> None)
    |> Set.ofSeq

let neighbours (x, y) = [
    x, y - 1
    x, y + 1
    x - 1, y
    x + 1, y
]

let countIntersections view =
    let tiles = scaffoldFrom view
    tiles
    |> Set.filter (fun pos -> neighbours pos |> List.forall (fun n -> Set.contains n tiles))
    |> Seq.sumBy (fun (x, y) -> x * y)

countIntersections example

// %%
let part1 input =
    input
    |> parse
    |> renderCamera
    |> countIntersections
part1 input
