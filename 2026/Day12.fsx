#load "../utils.fsx"
open Utils

let input = GetData 12
let example = GetExample 12 1
example

// %%

type Vec2 = int*int

type MundaneRoom = Set<Vec2>
type RecursiveRoom = Map<Vec2, char>

type Room = { Mundane: MundaneRoom; Recursive: RecursiveRoom; Size: int }

let parseRecursive input : RecursiveRoom =
    ToGrid input |> Map.ofArray
    
let parseMundane input : MundaneRoom =
    PositionsOf '.' input

let parseRoom roomText =
    let [| name; recursive; mundane |] = GetBlocks roomText
    
    let size = recursive.IndexOf ("\n")
    
    name[6], {Recursive = parseRecursive recursive; Mundane = parseMundane mundane; Size = size}

let parse input =
    Split "\n\n\n" input
    |> Array.map parseRoom
    |> Map.ofArray
    
parse example |> Map.tryFind 't'

// %%

type Door = Left | Right | Top | Bottom
let doorPosition size direction =
    let middle = size / 2
    match direction with
    | Left -> (0, middle)
    | Right -> (size - 1, middle)
    | Top -> (middle, 0)
    | Bottom -> (middle, size - 1)
    

// %%
let neighbours (x, y) = [ x + 1, y; x - 1, y; x, y + 1; x, y - 1 ]

let bfs (room:MundaneRoom) start =
    let isPath pos = Set.contains pos room

    // every tile in frontier is `step` moves from start
    let rec loop distances frontier step =
        if List.isEmpty frontier then distances else

        let isNew pos = not (Map.containsKey pos distances)
        let next =
            frontier
            |> List.collect neighbours
            |> List.filter isPath
            |> List.filter isNew
            |> List.distinct
        let distances =
            next
            |> List.fold (fun distances pos -> Map.add pos (step + 1L) distances) distances
        loop distances next (step + 1L)

    loop (Map [ (start, 0L) ]) [ start ] 0L

(parse example)['T'] |> fun r -> bfs r.Mundane (doorPosition r.Size Left) 

// %%
let doors = [ Left; Right; Top; Bottom ]

let doorTable (room: Room) : Map<Door * Door, int64> =
    [ for fromDoor in doors do
        let distances = bfs room.Mundane (doorPosition room.Size fromDoor)
        for toDoor in doors do
            match Map.tryFind (doorPosition room.Size toDoor) distances with
            | Some distance when fromDoor <> toDoor -> (fromDoor, toDoor), distance
            | _ -> () ]
    |> Map.ofList

doorTable (parse input).['T']

// %%
// room, door->door, cost
type EdgeTables = Map<char, Map<Door * Door, int64>>

let across (x, y) door =
    match door with
    | Left -> (x - 1, y), Right
    | Right -> (x + 1, y), Left
    | Top -> (x, y - 1), Bottom
    | Bottom -> (x, y + 1), Top

let getEdges (tables: EdgeTables) (room: Room) (cell, door) =
    let inside =
        tables[room.Recursive[cell]]
        |> Map.toList
        |> List.filter (fun ((fromDoor, _), _) -> fromDoor = door)
        |> List.map (fun ((_, toDoor), cost) -> (cell, toDoor), cost)
    let nextCell, nextDoor = across cell door
    let outside = if Map.containsKey nextCell room.Recursive then [ ((nextCell, nextDoor), 1L) ] else []
    inside @ outside

let dijkstraOverRoom (tables: EdgeTables) room start =
    let rec loop queue (finished: Map<Vec2 * Door, int64>) =
        if Set.isEmpty queue then finished else
        let cost, node as cheapest = Set.minElement queue
        let queue = Set.remove cheapest queue
        
        if Map.containsKey node finished
        then loop queue finished
        else
            let queue =
                getEdges tables room node
                |> List.fold (fun queue (next, edgeCost) -> Set.add (cost + edgeCost, next) queue) queue
            loop queue (Map.add node cost finished)
    
    loop (Set.singleton (0L, start)) Map.empty

let compositeTable (tables: EdgeTables) (room: Room) =
    [ for fromDoor in doors do
        let costs = dijkstraOverRoom tables room (doorPosition room.Size fromDoor, fromDoor)
        for toDoor in doors do
            match Map.tryFind (doorPosition room.Size toDoor, toDoor) costs with
            | Some cost when fromDoor <> toDoor -> (fromDoor, toDoor), cost
            | _ -> () ]
    |> Map.ofList

// %%
let part1 input =
    let rooms = parse input
    let mundaneTables = rooms |> Map.map (fun _ room -> doorTable room)
    let nextLevel tables _ = rooms |> Map.map (fun _ room -> compositeTable tables room)
    let tables = [ 1 .. 9 ] |> List.fold nextLevel mundaneTables
    tables['T'][(Left, Right)]

part1 example

// %%
part1 input