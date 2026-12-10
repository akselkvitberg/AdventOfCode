#load "../utils.fsx"
open Utils

let input = GetData 9
let example = GetExample 9 1
example

// %%
type Dir = N | E | S | W
type Pos = int * int

let allDirs = [N; E; S; W]

let shapes = Map [
    '|', set [N; S]
    '-', set [E; W]
    '7', set [W; S]
    'J', set [W; N]
    'F', set [E; S]
    'L', set [E; N]
]

let printTimes : Map<Set<Dir>, int64> = Map [
    shapes['|'], 2L
    shapes['-'], 3L
    shapes['F'], 5L
    shapes['7'], 7L
    shapes['L'], 11L
    shapes['J'], 13L
]

let neighbour (x, y) dir =
    match dir with
    | N -> x, y - 1
    | S -> x, y + 1
    | E -> x + 1, y
    | W -> x - 1, y

let parse input =
    ToGrid input
        |> Array.filter (fun (_, c) -> c <> '#')
        |> Map.ofArray
parse example


// %%

type Board = {
    Connected: Map<Pos, Set<Pos>>   // neighbours the tile definitely connects to
    Undecided: Map<Pos, Set<Pos>>   // neighbours where it is still open
}

let addLink a b (links: Map<Pos, Set<Pos>>) =
    links
    |> Map.add a (Set.add b links[a])
    |> Map.add b (Set.add a links[b])

let removeLink a b (links: Map<Pos, Set<Pos>>) =
    links
    |> Map.add a (Set.remove b links[a])
    |> Map.add b (Set.remove a links[b])

type Decision =
    | Connect of Pos * Pos
    | Disconnect of Pos * Pos

let applyDecision (board: Board) decision =
    match decision with
    | Connect (a, b) ->
        { Connected = addLink a b board.Connected
          Undecided = removeLink a b board.Undecided }
    | Disconnect (a, b) ->
        { board with Undecided = removeLink a b board.Undecided }

let createBoard tiles =
    let isTile pos = Map.containsKey pos tiles

    let openNeighbours pos =
        allDirs
        |> List.map (neighbour pos)
        |> List.filter isTile
        |> Set.ofList

    let start = {
        Connected = tiles |> Map.map (fun _ _ -> Set.empty)
        Undecided = tiles |> Map.map (fun pos _ -> openNeighbours pos)
    }

    // the traces we can already see decide all of their connections
    let decisionsFor (pos, c) =
        allDirs
        |> List.filter (fun dir -> isTile (neighbour pos dir))
        |> List.map (fun dir ->
            let adj = neighbour pos dir
            if Set.contains dir shapes[c] then Connect (pos, adj)
            else Disconnect (pos, adj))

    tiles
    |> Map.toList
    |> List.filter (fun (_, c) -> c <> '.')
    |> List.collect decisionsFor
    |> List.fold applyDecision start
    
parse input |> createBoard


// %%
let decideByCount (board: Board) pos =
    let connected = board.Connected[pos]
    let undecided = board.Undecided[pos]
    if Set.count connected = 2 then
        [ for adj in undecided -> Disconnect (pos, adj) ]
    elif Set.count connected + Set.count undecided <= 2 then
        [ for adj in undecided -> Connect (pos, adj) ]
    else []

let touchedBy decisions =
    decisions
    |> List.collect (fun decision -> match decision with | Connect (a,b) | Disconnect (a,b) -> [a;b])
    |> Set.ofList

let rec applyRules board (toCheck: Set<Pos>) =
    if Set.isEmpty toCheck then board else

    let pos = Set.minElement toCheck
    let decisions = decideByCount board pos
    let board = List.fold applyDecision board decisions
    let toCheck = Set.union (Set.remove pos toCheck) (touchedBy decisions)
    applyRules board toCheck

// %%
let shapeOf pos connected =
    allDirs
    |> List.filter (fun dir -> Set.contains (neighbour pos dir) connected)
    |> Set.ofList

let tileCost ((x, y) as pos, connected) =
    printTimes[shapeOf pos connected] * int64 (1 + y + 1000 * x)

let boardCost (board: Board) =
    board.Connected
    |> Map.toSeq
    |> Seq.filter (fun (_, connected) -> Set.count connected = 2)
    |> Seq.sumBy tileCost

// %%
let part1 input =
    let board = parse input |> createBoard
    let allTiles = board.Connected |> Map.keys |> Set.ofSeq
    applyRules board allTiles
    |> boardCost

part1 example

// %%
part1 input

// %%
let chainEnds (board: Board) =
    board.Connected
    |> Map.filter (fun _ connected -> Set.count connected = 1)
    |> Map.keys

let otherEnd (board: Board) start =
    let rec walk prev cur length =
        let next = Set.remove prev board.Connected[cur]
        if Set.isEmpty next then cur, length
        else walk cur (Set.minElement next) (length + 1)
    walk start start 1

let decideByLoop (board: Board) =
    let total = Map.count board.Connected
    [ for pos in chainEnds board do
        let other, length = otherEnd board pos
        if Set.contains other board.Undecided[pos] && length < total then
            yield Disconnect (pos, other) ]

let rec repair board toCheck =
    let board = applyRules board toCheck
    let decisions = decideByLoop board
    if List.isEmpty decisions then board
    else repair (List.fold applyDecision board decisions) (touchedBy decisions)

// %%
let part2 input =
    let board = parse input |> createBoard
    let allTiles = board.Connected |> Map.keys |> Set.ofSeq
    repair board allTiles
    |> boardCost

part2 example

// %%
part2 input

// %%
