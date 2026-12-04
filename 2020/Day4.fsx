#load "../utils.fsx"
open Utils

let input = GetData 4
let example = GetExample 4 1
example

// %%
let parseBlock (block:string) =
    block.Split([| ' '; '\n' |])
    |> Array.map (Split ":")
    |> Array.map (function [|a;b|] -> a,b)
    |> Map.ofArray
    

let parse input =
    GetBlocks input |> Array.map parseBlock

parse example

// %%
let requiredFields = set [ "byr"; "iyr"; "eyr"; "hgt"; "hcl"; "ecl"; "pid"; "cid" ]

let hasAllFields passport =
    Map.keys passport
    |> Set.ofSeq
    |> Set.add "cid"
    |> (=) requiredFields

let rec part1 input =
    parse input
    |> Array.filter hasAllFields
    |> Array.length

part1 example

// %%
part1 input

// %%

let between low high n = low <= n && n <= high

let isValidField (key, value) =
    match key, value with
    | "byr", Int year -> between 1920 2002 year
    | "iyr", Int year -> between 2010 2020 year
    | "eyr", Int year -> between 2020 2030 year    
    | "hgt", Regex @"^(\d+)cm$" [ Int cm ] -> between 150 193 cm
    | "hgt", Regex @"^(\d+)in$" [ Int inches ] -> between 59 76 inches
    | "hcl", Regex @"#[\da-f]{6}" [] -> true
    | "ecl", ("amb"|"blu"|"brn"|"gry"|"grn"|"hzl"|"oth") -> true
    | "pid", Regex "^\d{9}$" [] -> true
    | "cid", _ -> true
    | _ -> false
    
let hasValidFields passport =
    Map.toSeq passport
    |> Seq.forall isValidField

let part2 input =
    parse input
    |> Array.filter hasAllFields
    |> Array.filter hasValidFields
    |> Array.length

let invalidExamples = GetExample 4 3
let validExamples = GetExample 4 4

part2 invalidExamples, part2 validExamples

// %%
part2 input