#load "../utils.fsx"
open Utils

let input = GetData 6
let example = GetExample 6 2
example

// %%

let parse input =
    GetBlocks input
    |> Array.map (fun l -> l |> GetLines |> Array.map Set.ofSeq)

parse example

// %%
let rec part1 input =
    parse input
    |> Array.sumBy (Set.unionMany >> Set.count)

part1 example

// %%
part1 input

// %%
let rec part2 input =
    parse input
    |> Array.sumBy (Set.intersectMany >> Set.count)

part2 example

// %%
part2 input

// %%
