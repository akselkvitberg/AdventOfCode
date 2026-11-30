#load "../utils.fsx"
open Utils

let input = GetRawData 20

let example1 = GetRawExample 20 1
let example2 = GetRawExample 20 2

example1


// %%
type Vec2 = int * int
let neighbours (x, y) : Vec2 list =
    [ x, y - 1
      x, y + 1
      x - 1, y
      x + 1, y ]
    
type Maze = { Start: Vec2; End: Vec2; Portals: Map<Vec2, Vec2>; Floor: Set<Vec2>; }

let tryCompletePortal floor letters (p1, first) p2 =
    match Map.tryFind p2 letters with
    | None -> None
    | Some second ->
        // find where the connecting floor is - return AA, (x,y)
        let neighbours = neighbours p1 @ neighbours p2
        Some ($"{first}{second}", neighbours |> List.find (fun p -> Set.contains p floor))

// next letter can only be to the right or below it
let nextLetterPositions ((x,y), _) =
    [x+1, y; x,y+1]

let tryFindPortal floor letters letter =
    nextLetterPositions letter
    |> List.tryPick (tryCompletePortal floor letters letter)

let findPortals grid floor =
    let letters = Array.filter (snd >> System.Char.IsLetter) grid
    let letterMap = Map.ofArray letters
    letters |> Array.choose (tryFindPortal floor letterMap)
// %%

let tryGetPortalMap array =
    match array with
    | [| a;b |] -> [|a,b; b,a |]
    | _ -> [||]

let parse input =
    let grid = ToGrid input
    let floor = grid |> Array.filter (snd >> (=) '.') |> Array.map fst |> Set.ofArray
    let portals =
        findPortals grid floor
        |> Array.groupBy fst
        |> Array.map (fun (name, labels) -> name, Array.map snd labels)
        |> Map.ofArray

    let portalMap = portals.Values |> Seq.collect tryGetPortalMap |> Map.ofSeq

    {
        Start = portals["AA"] |> Array.head; End = portals["ZZ"] |> Array.head
        Floor = floor
        Portals = portalMap
    }

parse example1

// %%
let emptyQueue = [], []
let enqueue item = function fs, bs -> item::fs, bs

let rec dequeue queue =
    match queue with
    | [], [] -> None, ([], [])
    | fs, [] -> dequeue ([], List.rev fs)
    | fs, b :: bs -> Some b, (fs, bs)

let bfs maze =
    let isFloor p = Set.contains p maze.Floor
    let isNewState visited p = Set.contains p visited |> not
    let throughPortal p = Map.tryFind p maze.Portals |> Option.toList

    let rec loop queue visited =
        match dequeue queue with
        | None, _ -> None
        | Some (position, distance), _ when position = maze.End -> Some distance
        | Some (position, distance), queue ->
            let next =
                (neighbours position |> List.filter isFloor) @ throughPortal position
                |> List.filter (isNewState visited)

            let queue = next |> List.fold (fun acc p -> enqueue (p, distance + 1) acc) queue
            let visited = next |> List.fold (fun acc p -> Set.add p acc) visited
            loop queue visited

    loop (enqueue (maze.Start, 0) emptyQueue) (Set.singleton maze.Start)

let part1 input =
    parse input
    |> bfs
    |> Option.get

part1 example1

// %%
part1 input

// %%
let levelChange maze =
    let xs = maze.Floor |> Set.map fst
    let ys = maze.Floor |> Set.map snd
    let minX, maxX = Set.minElement xs, Set.maxElement xs
    let minY, maxY = Set.minElement ys, Set.maxElement ys
    fun (x, y) -> if x = minX || x = maxX || y = minY || y = maxY then -1 else 1

let recursiveBfs maze =
    let isFloor p = Set.contains p maze.Floor
    let isNewState visited state = Set.contains state visited |> not
    let levelChange = levelChange maze
    let maxLevel = 30 // trial and error, should be fast enough but also contain solution

    let throughPortal (p, level) =
        Map.tryFind p maze.Portals
        |> Option.map (fun partner -> partner, level + levelChange p)
        |> Option.filter (fun (_, level) -> level >= 0 && level <= maxLevel)
        |> Option.toList

    let rec loop queue visited =
        match dequeue queue with
        | None, _ -> None
        | Some ((position, level), distance), _ when position = maze.End && level = 0 -> Some distance
        | Some (position, level as state, distance), queue ->
            let next =
                (neighbours position |> List.filter isFloor |> List.map (fun p -> p, level)) @ throughPortal state
                |> List.filter (isNewState visited)

            let queue = next |> List.fold (fun acc s -> enqueue (s, distance + 1) acc) queue
            let visited = next |> List.fold (fun acc s -> Set.add s acc) visited
            loop queue visited

    let start = maze.Start, 0
    loop (enqueue (start, 0) emptyQueue) (Set.singleton start)

let part2 input =
    parse input
    |> recursiveBfs
    |> Option.get

let example3 = GetRawExample 20 3
part2 example3

// %%
part2 input

// %%
