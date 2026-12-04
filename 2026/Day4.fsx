#load "../utils.fsx"
open Utils

let input = GetData 4
let example = GetExample 4 1
example

// %%
let oneColor items = items |> Seq.distinctBy snd |> Seq.length = 1

let fits patternLength barcode =
    barcode
    |> Seq.indexed
    |> Seq.filter (snd >> (<>) '?') // ? can be any character so dose not matter for checks
    |> Seq.groupBy (fun (i, _) -> i % patternLength) // group all characters based on the position in the pattern
    |> Seq.forall (snd >> oneColor) // all characters in each group must be equal - if not then pattern does not match 

let findRequiredLength (barcode:string) =
    [1..barcode.Length]
    |> List.find (fun p -> fits p barcode)

let part1 input =
    GetLines input
    |> Array.sumBy findRequiredLength

part1 example

// %%
part1 input

// %%
let example2 = GetExample 4 2
let part2 (input:string) =
    let barcode = input.ReplaceLineEndings("")
    findRequiredLength barcode
part2 example2

// %%
part2 input