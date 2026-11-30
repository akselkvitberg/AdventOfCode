#load "../utils.fsx"
open Utils

let input = GetData 24

let example = """....#
#..#.
#..##
..#..
#...."""

example

// %%
let parse input =
    PositionsOf '#' input

parse example

// %%

let neighbours (x, y) =
    [ x, y - 1
      x, y + 1
      x - 1, y
      x + 1, y ]


let computeBugStatus bugs position =
    let hasBug p = Set.contains p bugs
    let bugCount = neighbours position |> List.filter hasBug |> List.length
    
    match hasBug position, bugCount with
    | true, 1 -> true // bug survives if exactly 1 bug next to it
    | false, (1|2) -> true // empty becomes bug if 1 or 2 bugs next to it
    | _ -> false 

let step bugs =
    [
        for x in 0..4 do
        for y in 0..4 do
            if computeBugStatus bugs (x,y) then (x,y)
    ]
    |> Set.ofList

let generator initial =
    Seq.unfold (fun state -> Some (state, step state)) initial

let biodiversity bugs =
    bugs |> Seq.sumBy (fun (x,y) -> pown 2 (y * 5 + x))

let part1 input =
    let bugs = parse input
    generator bugs
    |> Seq.scan (fun (seen, _) layout ->
        Set.add layout seen, (if Set.contains layout seen then Some layout else None))
        (Set.empty, None)
    |> Seq.pick snd
    |> biodiversity

part1 example
    

// %%
part1 input

// %%
type Direction =
    | Up
    | Down
    | Left
    | Right

let move (x, y) direction =
    match direction with
    | Up -> x, y - 1
    | Down -> x, y + 1
    | Left -> x - 1, y
    | Right -> x + 1, y

// move into middle tile in direction - applies to whole edge
let expandInto direction =
    match direction with
    | Up -> [ for x in 0..4 -> x, 4 ] // move up into bottom side
    | Down -> [ for x in 0..4 -> x, 0 ] // move down into top side
    | Left -> [ for y in 0..4 -> 4, y ] // moving left into the right side
    | Right -> [ for y in 0..4 -> 0, y ] // moving right into the left side 

// Moving off the edge - from middle of the outer grid, in direction
let expandOut direction = move (2, 2) direction

let isOutside (x, y) = x < 0 || x > 4 || y < 0 || y > 4

let recursiveNeighbours (level, x, y) =
    [ Up; Down; Left; Right ]
    |> List.collect (fun direction ->
        let next = move (x, y) direction

        if next = (2, 2) then
            expandInto direction |> List.map (fun (x, y) -> level + 1, x, y)
        elif isOutside next then
            let x, y = expandOut direction
            [ level - 1, x, y ]
        else
            let x, y = next
            [ level, x, y ])

//recursiveNeighbours (0, 3, 3) |> List.length
recursiveNeighbours (0, 3, 2) |> List.length
// %%
let recursiveStep bugs =
    let hasBug p = Set.contains p bugs
    let candidates = bugs |> Seq.collect recursiveNeighbours |> Set.ofSeq |> Set.union bugs

    candidates
    |> Set.filter (fun p ->
        let bugCount = recursiveNeighbours p |> List.filter hasBug |> List.length

        match hasBug p, bugCount with
        | true, 1 -> true
        | false, (1 | 2) -> true
        | _ -> false)

let part2 minutes input =
    let bugs = parse input |> Set.map (fun (x, y) -> 0, x, y)

    [ 1..minutes ]
    |> List.fold (fun bugs _ -> recursiveStep bugs) bugs
    |> Set.count

part2 10 example // 99

// %%
part2 200 input

// %%
