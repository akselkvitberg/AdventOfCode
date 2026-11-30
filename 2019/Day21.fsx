#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 21
input

// %%
let compile (lines: string list) =
    lines
    |> List.map (fun line -> line + "\n")
    |> String.concat ""
    |> Seq.map int64
    |> List.ofSeq

let runSpringdroid program (script: string list) =
    let outputs = execute (compile script) program
    match List.last outputs with
    | damage when damage > 255L -> Ok damage
    | _ -> outputs |> List.map char |> System.String.Concat |> Error

// %%

let walkScript =
    [ "NOT A J"
      "NOT B T"
      "OR T J"
      "NOT C T"
      "OR T J"
      "AND D J"
      "WALK" ]

let part1 input =
    runSpringdroid (parse input) walkScript

part1 input

// %%
let runScript =
    [ "NOT A J"
      "NOT B T"
      "OR T J"
      "NOT C T"
      "OR T J"
      "AND D J"
      "NOT E T"
      "NOT T T"
      "OR H T" 
      "AND T J"
      "RUN" ]

let part2 input =
    runSpringdroid (parse input) runScript

part2 input

// %%
