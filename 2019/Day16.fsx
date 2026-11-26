#load "../utils.fsx"
open System
open Utils

let input = GetData 16
let example = "80871224585914546619083218645595"
input

// %%
let parse (input:string) = input |> Seq.map charToInt |> Seq.toArray
parse example

// %%

let buildPattern n =
    let pattern = [|0; 1; 0; -1|] |> Array.collect (Array.replicate n)
    Seq.initInfinite (fun i -> pattern[ (i+1) % pattern.Length])

buildPattern 2 |> Seq.take 20 |> Seq.toArray

// %%
let calculateNumber ix (input:int array) =
    let pattern = buildPattern ix
    Seq.map2 (*) input pattern
    |> Seq.sum
    |> abs
    |> fun i -> i % 10

calculateNumber 1 [|1;2;3;4;5;6;7;8|]
// %%
let phase (list:int array) =
    list
    |> Array.mapi (fun i _ -> calculateNumber (i+1) list)

phase [|1;2;3;4;5;6;7;8|]

// %%
let part1 input =
    let list = parse input
    [1..100]
    |> List.fold (fun s _ -> phase s) list
    |> Array.take 8
    |> System.String.Concat
    
part1 example

// %%
part1 input

// %%
let fastPhase (digits: int array) =
    Array.scanBack (fun digit total -> (digit + total) % 10) digits 0
    |> Array.take digits.Length

fastPhase [| 5; 6; 7; 8 |]

// %%
let part2 input =
    let digits = parse input
    let offset = digits[0..6] |> System.String.Concat |> int
    let length = digits.Length * 10_000
    let tail = Array.init (length - offset) (fun i -> digits[(offset + i) % digits.Length])

    [1..100]
    |> List.fold (fun s _ -> fastPhase s) tail
    |> Array.take 8
    |> System.String.Concat

part2 "03036732577212944063491565474664" // 84462026

// %%
part2 input

// %%
