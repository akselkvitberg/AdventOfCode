#load "../utils.fsx"
open Utils

let input = GetData 10
let example = GetExample 10 1
example

// %%

let parse input =
    let adapters = GetLines input |> Array.map int
    let device = Array.max adapters + 3
    Array.concat [ [| 0 |]; adapters; [|device|] ] |> Array.sort

let differences joltages =
    joltages
    |> Array.pairwise
    |> Array.map (fun (a,b) -> b - a)

// %%

let part1 input =
    let diffs = parse input |> differences
    let ones = diffs |> Array.filter ((=) 1) |> Array.length
    let threes = diffs |> Array.filter ((=) 3) |> Array.length
    ones * threes

part1 example

// %%
part1 input

// %%
// Tribonacci numbers :)
let waysThroughRun = Map [
    1, 1L
    2, 2L
    3, 4L
    4, 7L
    5, 13L
    6, 24L
    7, 44L
]

let part2 input =
    let diffs = parse input |> differences
    let text = diffs |> Array.map string |> String.concat ""
    let runs = Matches "(1+)" text

    runs
    |> List.map (fun run -> waysThroughRun[run.Length])
    |> List.fold (*) 1L

let example2 = GetExample 10 2
part2 example2

// %%
part2 input
