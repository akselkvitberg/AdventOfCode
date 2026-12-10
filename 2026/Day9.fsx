#load "../utils.fsx"
open Utils

let input = GetData 9
let example = GetExample 9 1
example

// %%

type Dir = N | E | S | W

type Pos = int * int
type Shape = Set<Dir>
type Possibilities = Set<Shape>
type Grid = Map<Pos, Possibilities>

let shapes = Map [
    '|', set [N; S]
    '-', set [E; W]
    '7', set [W; S]
    'J', set [W; N]
    'F', set [E; S]
    'L', set [E; N]
]

let getEdges c =
    if c = '.' then shapes |> Map.values |> Set.ofSeq
    else set [shapes[c]]

// grid of possibilities
let parse input : Grid=
    ToGrid input
    |> Array.filter (snd >> (<>) '#')
    |> Map.ofArray
    |> Map.map (fun _ -> getEdges)

//parse example

// %%

let neighbour (x, y) dir =
    match dir with
    | N -> x, y - 1
    | S -> x, y + 1
    | E -> x + 1, y
    | W -> x - 1, y

let opposite dir =
    match dir with
    | N -> S
    | S -> N
    | E -> W
    | W -> E

// set of a shape with no connections
let noConnections = set [set []]
    
let getNeighbouringPossibilities (grid:Grid) pos dir : Possibilities =
    match Map.tryFind (neighbour pos dir) grid with
    | None -> noConnections
    | Some possibilities -> possibilities

let hasMatchingEdges (grid:Grid) (pos:Pos) (shape:Shape) =
    // a shape is still valid if
    // - the connecting edges has an opposite edge
    // - the non-connecting edges does not have a connection
    [N;S;E;W]
    |> List.forall (fun dir ->
        let hasEdge = Set.contains dir shape
        let possibilities = getNeighbouringPossibilities grid pos dir
        possibilities |> Set.exists (fun shape -> Set.contains (opposite dir) shape = hasEdge)
        )
    
let narrow grid pos (possibilities: Possibilities) =
    if possibilities.Count = 1 then possibilities else
    // filter out the edges that have no matching neighbouring edge
    Set.filter (hasMatchingEdges grid pos) possibilities

let rec settle grid =
    let next = Map.map (narrow grid) grid
    if next = grid then grid
    else settle next

// %%

let printTimes : Map<Shape, int64> = Map [
    shapes['|'], 2L
    shapes['-'], 3L
    shapes['F'], 5L
    shapes['7'], 7L
    shapes['L'], 11L
    shapes['J'], 13L
]

let getCost ((x,y), possibilities:Possibilities) =
    let shape = Seq.exactlyOne possibilities
    printTimes[shape] * int64 (1 + y + 1000 * x)

let calculatePrintCosts (grid:Grid) =
    Map.toSeq grid
    |> Seq.filter (snd >> Set.count >> (=) 1)
    |> Seq.sumBy getCost

// %%
let part1 input =
    parse input
    |> settle
    |> calculatePrintCosts

part1 example

// %%
part1 input
