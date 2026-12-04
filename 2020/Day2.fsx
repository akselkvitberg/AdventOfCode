#load "../utils.fsx"
open Utils

let input = GetData 2
let example = GetExample 2 1
input

// %%
let parseLine line =
    match line with
    | Regex "(\d+)-(\d+) (.): (.+)" [Int a; Int b; c; password] -> a, b, c[0], password

let parse input =
    input |> GetLines |> Array.map parseLine
    

// %%
let isValidMinMax (min, max, c, (password:string)) =
    let charCount = password |> Seq.filter (fun x -> x = c) |> Seq.length
    (min <= charCount) && charCount <= max

let part1 input =
    parse input
    |> Array.filter isValidMinMax
    |> Array.length

part1 example

// %%
part1 input

// %%
let isValidPosition (p1, p2, c, (password:string)) =
    (password[p1-1] = c) <> (password[p2-1] = c)

let part2 input =
    parse input
    |> Array.filter isValidPosition
    |> Array.length

part2 example
// %%
part2 input