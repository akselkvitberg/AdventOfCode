#load "../utils.fsx"
open Utils

let input = GetData 8
let example = GetExample 8 1
example

// %%

type Instruction = string * int
let parseLine line =
    match line with
    | Regex "(\w+) ([-+]\d+)" [op; Int value] -> op, value 
    | _ -> failwith line


let parse input =
    GetLines input |> Array.map parseLine

parse example

// %%
type State = { Pc: int; Acc: int; Visited: int Set }
let emptyState = { Pc = 0; Acc = 0; Visited = Set.empty}
// %%

let runNext ( instructions : Instruction array) (state: State) =
    let state = { state with Visited = state.Visited |> Set.add state.Pc }
    match instructions[state.Pc] with
    | "nop", _ -> { state with Pc = state.Pc + 1 }
    | "jmp", j -> { state with Pc = state.Pc + j }
    | "acc", a -> { state with Pc = state.Pc + 1; Acc = state.Acc + a }
    | _ -> failwith "Bad instruction"
    
type Result =
    | Looped of int
    | Ended of int

let runProgram instructions =
    let rec loop state =
        let state = runNext instructions state
        
        if state.Pc >= Seq.length instructions then Ended state.Acc
        elif Set.contains state.Pc state.Visited then Looped state.Acc
        else loop state
    
    loop emptyState

let part1 input =
    parse input
    |> runProgram

part1 input

// %%

let variants (instructions: Instruction array) =
    seq {
        for i in 0 .. instructions.Length - 1 do
            match instructions[i] with
            | "jmp", value -> yield Array.updateAt i ("nop", value) instructions
            | "nop", value -> yield Array.updateAt i ("jmp", value) instructions
            | _ -> ()
    }

variants (parse example) |> List.ofSeq

// %%

let part2 input =
    parse input
    |> variants
    |> Seq.map runProgram
    |> Seq.find _.IsEnded

part2 example

// %%
part2 input