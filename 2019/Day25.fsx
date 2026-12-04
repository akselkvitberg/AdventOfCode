#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 25

// %%

let toText outputs =
    outputs |> List.map char |> System.String.Concat

let runToText machine =
    match runUntilBlocked machine with
    | outputs, (NeedsInput machine | Halted machine) -> toText outputs, machine

let boot program = create program |> runToText

let send machine (command: string) =
    machine |> addInputs [ for c in command + "\n" -> int64 c ] |> runToText

let sendAll machine commands =
    commands |> List.fold (fun m command -> send m command |> snd) machine

// %%

type Room = { Name: string; Doors: string list; Items: string list }

let parseRoom (text: string) =
    let lines = GetLines text |> List.ofArray

    // Droid could be ejected back to checkpoint: one reply could describe two rooms. last "==" header is where the droid is now
    let roomLines = lines |> List.skip (lines |> List.findIndexBack (fun line -> line.StartsWith "=="))

    let listAfter header =
        match List.tryFindIndex ((=) header) roomLines with
        | None -> []
        | Some i ->
            roomLines
            |> List.skip (i + 1)
            |> List.takeWhile (fun line -> line.StartsWith "- ")
            |> List.map (fun line -> line.Substring 2)

    { Name = roomLines.Head.Trim('=', ' ')
      Doors = listAfter "Doors here lead:"
      Items = listAfter "Items here:" }

let unwantedItems = set [ "infinite loop"; "escape pod"; "molten lava"; "photons"; "giant electromagnet" ]

let safeItems room = room.Items |> List.filter (unwantedItems.Contains >> not)

// %%
let explore (startText, startMachine) =
    let rec loop queue seen found =
        match queue with
        | [] -> found
        | (text, machine, path) :: rest ->
            let room = parseRoom text

            if Set.contains room.Name seen then
                loop rest seen found
            else
                let next =
                    room.Doors
                    |> List.map (fun door ->
                        let text, machine = send machine door
                        text, machine, path @ [ door ])

                loop (rest @ next) (Set.add room.Name seen) (Map.add room.Name (room, path) found)

    loop [ (startText, startMachine, []) ] Set.empty Map.empty

let opposite direction =
    match direction with
    | "north" -> "south"
    | "south" -> "north"
    | "east" -> "west"
    | "west" -> "east"
    | other -> failwith $"not a direction: {other}"

/// The moves that undo a path
let wayBack path = path |> List.rev |> List.map opposite

// %%
let tryItems machine floorDoor allItems keep =
    let machine = List.except keep allItems |> List.map (fun item -> $"drop {item}") |> sendAll machine

    match send machine floorDoor |> fst with
    | Regex @"(\d+) on the keypad" [ password ] -> Some password
    | _ -> None

let part1 input =
    let start = boot (parse input)
    let _, startMachine = start
    let rooms = explore start

    let itemRooms = rooms.Values |> List.ofSeq |> List.filter (fun (room, _) -> safeItems room <> [])

    let items = itemRooms |> List.collect (fst >> safeItems)

    let collectItems =
        itemRooms
        |> List.collect (fun (room, path) -> path @ [ for item in safeItems room -> $"take {item}" ] @ wayBack path)

    let checkpoint, checkpointPath = rooms["Security Checkpoint"]
    let atCheckpoint = sendAll startMachine (collectItems @ checkpointPath)

    let floorDoor =
        checkpoint.Doors
        |> List.find (fun door -> (send atCheckpoint door |> fst).Contains "Pressure-Sensitive Floor")

    allCombinations items |> Seq.pick (tryItems atCheckpoint floorDoor items)

part1 input