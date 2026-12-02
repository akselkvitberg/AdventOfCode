#load "../utils.fsx"
open Utils

let input = GetData 2
let example1 = "roygbv"
let example2 = "vbgyor"
let example3 = "vvvvvv"


// %%
let waypointSequence = "roygbv" |> Seq.mapi (fun i x -> x,i) |> Map.ofSeq
let wayPointLength = Map.count waypointSequence

type State = { Position: int; CurrentIndex: int }
let initialState = { Position = 0; CurrentIndex = 0 }

let moveTo state next =
    let nextIndex = Map.find next waypointSequence
    let nextIndex' =
        if nextIndex <= state.CurrentIndex then (nextIndex + wayPointLength)
        else nextIndex
        
    let steps = nextIndex' - state.CurrentIndex
    
    {
        Position = state.Position + steps
        CurrentIndex = nextIndex
    }

"obbvb" |> Seq.scan moveTo initialState |> List.ofSeq

// %%
let runProgram input =
    input |> Seq.fold moveTo initialState

let part1 input =
    runProgram input
    |> _.Position

part1 example1

// %%
part1 input

// %%

let rec pickBestInstruction state availableInputs =
    if Map.isEmpty availableInputs then state else
    let next, state = availableInputs |> Map.keys |> Seq.map (fun k -> k, moveTo state k) |> Seq.maxBy (snd >> _.Position)
    let availableInputs = availableInputs |> Map.change next (Option.bind (fun n -> if n > 1 then Some (n-1) else None))
    pickBestInstruction state availableInputs 

let part2 (input:string) =
    let availableInputs = input |> Seq.countBy id |> Map.ofSeq
    pickBestInstruction initialState availableInputs
    |> _.Position
    
part2 "rybryb"

// %%
part2 input
