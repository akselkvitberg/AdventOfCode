#load "../utils.fsx"
open Utils

let input = GetData 18

let example = GetExample 18 9
example

// %%
type Vec2 = int * int
type Maze = { Start: Vec2 list; Keys: Map<Vec2, char>; Doors: Map<Vec2, char>; OpenPassages: Set<Vec2> }

let parse input =
    let grid = ToGrid input

    let openPassages = grid |> Array.filter (snd >> (<>) '#') |> Array.map fst |> Set.ofArray
    let keys = grid |> Array.filter (fun (_, c) -> c >= 'a' && c <= 'z') |> Map.ofArray
    let doors = grid
                |> Array.filter (fun (_, c) -> c >= 'A' && c <= 'Z')
                |> Array.map (fun (p, c) -> p, charToLower c)
                |> Map.ofArray

    let start = grid |> Array.filter (fun (_, c) -> c = '@') |> Array.map fst |> List.ofArray
    { Start = start
      Keys = keys
      Doors = doors
      OpenPassages = openPassages }

parse example


// %%
let emptyQueue = [], []
let enqueue item = function fs, bs -> item::fs, bs

let rec dequeue queue =
    match queue with
    | [], [] -> None, ([], [])
    | fs, [] -> dequeue ([], List.rev fs)
    | fs, b :: bs -> Some b, (fs, bs)

let neighbours (x, y) : Vec2 list =
    [ x, y - 1
      x, y + 1
      x - 1, y
      x + 1, y ]

// distances from every key to every other key (+ start) and doors passed
let reachableKeys maze from =
    let isOpenPassage p = Set.contains p maze.OpenPassages
    let isNewState visited p = Set.contains p visited |> not
    let tryCollectDoor doors p =
        match Map.tryFind p maze.Doors with
        | Some door -> Set.add door doors
        | None -> doors
    let tryCollectKey (p,doors, distance) =
        Map.tryFind p maze.Keys
        |> Option.map (fun key -> (key, distance, doors))

    let rec loop queue visited foundEdges =
        match dequeue queue with
        | None, _ -> foundEdges
        | Some (position, doors, distance), queue ->
            let next =
                neighbours position
                |> List.filter isOpenPassage
                |> List.filter (isNewState visited)
                |> List.map (fun p ->
                    let doors = tryCollectDoor doors p
                    p, doors, distance + 1)

            let found = (List.choose tryCollectKey next) @ foundEdges

            let queue = next |> List.fold (fun acc state -> enqueue state acc) queue
            let visited = next |> List.fold (fun acc (p, _, _) -> Set.add p acc) visited
            loop queue visited found

    loop (enqueue (from, Set.empty, 0) emptyQueue) (Set.singleton from) []

let startNames maze = maze.Start |> List.mapi (fun i _ -> intToChar i)

let buildGraph maze =
    let startPoints = List.zip (startNames maze) maze.Start
    let points = startPoints @ [ for KeyValue (pos, key) in maze.Keys -> key, pos ]
    points
    |> List.map (fun (name, pos) -> name, reachableKeys maze pos)
    |> Map.ofList

buildGraph (parse example) |> Map.find '0'


// %%
let dijkstra (graph: Map<char, (char * int * Set<char>) list>) starts allKeys =
    let isNewKey keys (key, _, _) = Set.contains key keys |> not
    let canOpenDoorsOnTheWay keys (_, _, doors) = Set.isSubset doors keys

    let collectKey cost keys nodes robot (key, distance, _) =
        cost + distance, (List.updateAt robot key nodes, Set.add key keys)

    let rec loop queue visited =
        if Set.isEmpty queue then None
        else
            let cost, (nodes, keys) as current = Set.minElement queue
            let queue = Set.remove current queue

            if keys = allKeys then Some cost
            elif Set.contains (nodes, keys) visited then loop queue visited
            else
                let next =
                    nodes
                    |> List.indexed
                    |> List.collect (fun (robot, node) ->
                        graph[node]
                        |> List.filter (isNewKey keys)
                        |> List.filter (canOpenDoorsOnTheWay keys)
                        |> List.map (collectKey cost keys nodes robot))

                let queue = Set.union queue (Set.ofList next)
                let visited = Set.add (nodes, keys) visited
                loop queue visited

    loop (Set.singleton (0, (starts, Set.empty))) Set.empty

let solve maze =
    let allKeys = maze.Keys |> Map.values |> Set.ofSeq
    let graph = buildGraph maze
    let starts = startNames maze
    dijkstra graph starts allKeys |> Option.get

let part1 input = parse input |> solve

part1 example

// %%
part1 input

// %%
let alterMaze maze =
    let x,y as pos = maze.Start |> List.head
    let neighbours = neighbours pos
    let blockedOffPassages = pos :: neighbours |> Set.ofList
    let openPassages = Set.difference maze.OpenPassages blockedOffPassages

    let startPositions = [
        x-1, y-1
        x-1, y+1
        x+1, y-1
        x+1, y+1
    ]
    
    {maze with Start = startPositions; OpenPassages = openPassages}
    

// %%
let part2 input =
    input
    |> parse
    |> alterMaze
    |> solve

GetExample 18 19 |> parse |> solve

// %%
part2 input