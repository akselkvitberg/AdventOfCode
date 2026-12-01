#load "../utils.fsx"
open Utils

let input = GetData 1
let example = GetExample 1 1
example

// %%
let parse input = GetLines input |> Array.map int
parse example

// %%
let getXCommon sort list =
    list
    |> Array.countBy id
    |> sort snd
    |> Array.take 3
    |> Array.map fst

let getMostCommon list = getXCommon Array.sortByDescending list

let partX func input =
    input
    |> parse
    |> func
    |> Array.fold (*) 1

let part1 input = partX getMostCommon input

part1 example
    

// %%
part1 input

// %%
let getLeastCommon list = getXCommon Array.sortBy list

// %%

let part2 input = partX getLeastCommon input

part2 example

// %%
part2 input
