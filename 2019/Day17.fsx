#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let input = GetData 17
let example = GetExample 17 1
example

// %%
let renderCamera instructions =
    instructions
    |> execute []
    |> List.map char
    |> System.String.Concat

parse input |> renderCamera

// %%
let scaffoldFrom view =
    ToGrid view
    |> Seq.choose (fun (pos, c) ->
        match c with
        | '#' | '^' | 'v' | '<' | '>' -> Some pos
        | _ -> None)
    |> Set.ofSeq

let neighbours (x, y) = [
    x, y - 1
    x, y + 1
    x - 1, y
    x + 1, y
]

let countIntersections view =
    let tiles = scaffoldFrom view
    tiles
    |> Set.filter (fun pos -> neighbours pos |> List.forall (fun n -> Set.contains n tiles))
    |> Seq.sumBy (fun (x, y) -> x * y)

countIntersections example

// %%
let part1 input =
    input
    |> parse
    |> renderCamera
    |> countIntersections
part1 input

// %%
let direction robot =
    match robot with
    | '^' -> (0, -1)
    | 'v' -> (0, 1)
    | '<' -> (-1, 0)
    | '>' -> (1, 0)

let robotStart view =
    let pos, robot = ToGrid view |> Seq.find (fun (_, c) -> "^v<>".Contains c)
    pos, direction robot

let add (x, y) (dx, dy) = x + dx, y + dy
let turnLeft (dx, dy) = dy, -dx
let turnRight (dx, dy) = -dy, dx

let walk scaffold (start, direction) =
    let onScaffold pos = Set.contains pos scaffold

    let rec straight pos direction steps =
        let nextPos = add pos direction
        if onScaffold nextPos
            then straight nextPos direction (steps + 1)
            else pos, steps

    let rec loop pos direction moves =
        let turn =
            if onScaffold (add pos (turnLeft direction)) then Some ("L", turnLeft direction)
            elif onScaffold (add pos (turnRight direction)) then Some ("R", turnRight direction)
            else None

        match turn with
        | None -> List.rev moves
        | Some (letter, direction) ->
            let pos, steps = straight pos direction 0
            loop pos direction (string steps :: letter :: moves)

    loop start direction []

let path view = walk (scaffoldFrom view) (robotStart view)

// %%
let joined (moves: string list) = String.concat "," moves

let fitsMemory moves = (joined moves).Length <= 20

let startsWith prefix list =
    List.length prefix <= List.length list && List.take (List.length prefix) list = prefix

let rec compress functions main path =
    match path with
    | [] -> Some (List.rev main, functions)
    | _ when List.length main = 10 -> None // too big for memory
    | _ ->
        let reuse =
            functions
            |> List.indexed
            |> List.filter (fun (_, f) -> startsWith f path)
            |> List.map (fun (i, _) -> i, functions)

        let define =
            if List.length functions = 3 then []
            else
                [ 1 .. List.length path ]
                |> List.map (fun n -> List.take n path)
                |> List.takeWhile fitsMemory
                |> List.map (fun f -> List.length functions, functions @ [ f ])

        reuse @ define
        |> List.tryPick (fun (i, functions) ->
            compress functions (i :: main) (List.skip (List.length functions[i]) path))

path (parse input |> renderCamera) |> compress [] []

// %%
let part2 input =
    let program = parse input
    let main, functions = program |> renderCamera |> path |> compress [] [] |> Option.get

    let lines =
        [ joined (main |> List.map (fun i -> [ "A"; "B"; "C" ][i]))
          yield! functions |> List.map joined
          "n" ]

    let inputs = [ for line in lines do for c in line + "\n" -> int64 c ]

    program
    |> Array.updateAt 0 2L
    |> execute inputs
    |> List.last

part2 input
