#load "../utils.fsx"
open Utils

let input = GetData 1
let example = GetExample 1 1
example

// %%
let parse input = GetLines input |> Array.map int |> List.ofArray

let rec combinations k list =
    match k, list with
    | 0, _ -> [ [] ]
    | _, [] -> []
    | k, x :: rest ->
        (combinations (k - 1) rest |> List.map (fun group -> x :: group))
        @ combinations k rest
        
let partX k input =
    let list = parse input
    combinations k list
    |> List.find (fun l -> List.sum l = 2020)
    |> List.fold (*) 1
    
// %%
let part1 = partX 2

part1 input

// %%
let part2 = partX 3
part2 input