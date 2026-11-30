#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 23
input

// %%
let boot program address =
    create program |> addInputs [ int64 address ]

type State = Map<int, Machine*int64 list>

let createState program: State = List.map (fun address -> address, (boot program address, [])) [0..49] |> Map.ofList

// %%

let runMachineRound address (machine, queue) =
    let inputs = if List.isEmpty queue then [-1L] else queue
    let outputs, result = machine |> addInputs inputs |> runUntilBlocked
    let packets = outputs |> List.chunkBySize 3 |> List.map (fun [a;b;c] -> int a,[b;c])
    match result with
    | NeedsInput machine -> machine, packets
    | _ -> failwith "Unexpected exit"


let runOneRound (state:State) =
    let results = Map.map runMachineRound state
    let packets = results |> Map.values |> Seq.collect snd |> List.ofSeq

    let queues =
        packets
        |> List.groupBy fst
        |> List.map (fun (address, sent) -> address, List.collect snd sent)
        |> Map.ofList

    let newState: State =
        results |> Map.map (fun address (machine, _) -> machine, Map.tryFind address queues |> Option.defaultValue [])

    let outside = packets |> List.filter (fun (address, _) -> not (Map.containsKey address state))
    let isIdle = List.isEmpty packets && state |> Map.forall (fun _ (_, queue) -> List.isEmpty queue)
    newState, outside, isIdle

// %%
let rec runUntilPacketTo255 state =
    let state, outside, _ = runOneRound state
    match outside |> List.tryFind (fun (address, _) -> address = 255) with
    | Some (_, [ _; y ]) -> y
    | _ -> runUntilPacketTo255 state

let part1 input =
    parse input |> createState |> runUntilPacketTo255

part1 input

// %%

let addInputToZero (state:State) packet : State =
    let (machine, _) = Map.find 0 state
    Map.add 0 (machine, packet) state

let rec runUntilTwoIdenticalYs state nat lastSentY =
    let state, outside, isIdle = runOneRound state
    let nat =
        outside
        |> List.tryFindBack (fun (address, _) -> address = 255)
        |> Option.map snd
        |> Option.orElse nat

    match isIdle, nat with
    | true, Some [ _; y ] when Some y = lastSentY -> y
    | true, Some ([ _; y ] as packet) -> runUntilTwoIdenticalYs (addInputToZero state packet) nat (Some y)
    | _ -> runUntilTwoIdenticalYs state nat lastSentY

let part2 input =
    parse input |> createState |> (fun s -> runUntilTwoIdenticalYs s None None)

part2 input