#load "../utils.fsx"
#load "Intcode.fsx"
open System.Runtime.InteropServices
open Intcode
open Utils

let input = GetData 15
input

// %%
type Vec2 = int*int

let emptyQueue = [],[]
let enqueue item = function fs, bs -> item::fs, bs

let rec dequeue queue =
    match queue with
    | [],[] -> None, ([],[])
    | fs, [] -> dequeue ([],List.rev fs)
    | fs, b::bs -> Some b, (fs, bs)

// in reading order
type BotOutcome = Moved | AtOxygen
type Result =
    | FoundOxygen of Vec2*Machine*int
    | ExhaustedSearch of Map<Vec2,int>
let getNeighbours machine (y, x) =
    [
        (y-1, x), machine |> addInputs [1L] |> runUntilBlocked
        (y+1, x), machine |> addInputs [2L] |> runUntilBlocked
        (y, x-1), machine |> addInputs [3L] |> runUntilBlocked
        (y, x+1), machine |> addInputs [4L] |> runUntilBlocked
    ]
    |> List.choose (fun (p, result) ->
        match result with
        | [0L], _ -> None
        | [1L], NeedsInput machine -> Some (p, machine, Moved)
        | [2L], NeedsInput machine -> Some (p,machine, AtOxygen)
         )

let bfs start machine =
    let rec loop queue visited =
        let item, queue = dequeue queue
        match item with
        | None -> ExhaustedSearch visited
        | Some (node, machine, AtOxygen, cost) -> FoundOxygen (node, machine, cost)
        | Some (node,machine, Moved, cost) ->
            let next = getNeighbours machine node |> List.filter (fun (n,_,_) -> Map.containsKey n visited |> not)
            
            let queue = next |> List.fold (fun acc (n, m, s) -> enqueue (n, m, s, (cost + 1)) acc) queue
            let visited = next |> List.fold (fun acc (n,m,s) -> Map.add n (cost + 1) acc) visited
            loop queue visited

    loop (emptyQueue |> enqueue (start, machine, Moved, 0)) (Map.ofList [start, 0])

// %%
let part1 input =
    let machine = parse input |> create
    let outcome = bfs (0,0) machine
    match outcome with
    | FoundOxygen (_, _, cost) -> cost
    | _ -> failwith "Error in code"

part1 input
    

// %%
let part2 input=
    let machine = parse input |> create
    let outcome = bfs (0,0) machine
    match outcome with
    | FoundOxygen (pos, machine, _) ->
        match bfs pos machine with
        | ExhaustedSearch visited -> visited |> Map.values |> Seq.max
        | FoundOxygen (pos,_,_) -> failwith "Found oxygen: {pos} - should not happen (are there more oxygen sources?)"
    | _ -> failwith "Error in code"

part2 input
