#load "../utils.fsx"
open Utils

let input = GetData 10
let example = GetExample 10 1
example

// %%

type Vec2 = int * int
type Paths = Set<Vec2>
type Region = { Paths: Set<Vec2>; Robots: Vec2 list; Shelters: Set<Vec2>; Crystals: Set<Vec2> }


let parseRegion region : Region =
    let grid = region |> ToGrid
    let robots = filterGrid '@' grid
    let shelters = filterGrid 'S' grid
    let paths = filterGrid '.' grid
    let crystals = filterGrid '#' grid
    {
        Paths = [ paths; shelters; robots] |> Set.unionMany
        Robots = robots |> Set.toList
        Shelters = shelters
        Crystals = crystals
    }

let parse input =
    GetBlocks input |> Array.map parseRegion
    
parse example

// %%
let neighbours (x, y) = [ x + 1, y; x - 1, y; x, y + 1; x, y - 1 ]

let bfs region start =
    let isPath pos = Set.contains pos region.Paths
    let isShelter pos = Set.contains pos region.Shelters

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
            |> List.fold (fun distances pos -> Map.add pos (step + 1) distances) distances
        loop distances next (step + 1)

    loop (Map [ (start, 0) ]) [ start ] 0
    |> Map.filter (fun pos _ -> isShelter pos)

// %%
let calculateRegion region =
    let robotDistances = region.Robots |> List.map (bfs region)

    let placeRobot (costs: Map<Set<Vec2>, int>) (distances: Map<Vec2, int>) =
        [ for KeyValue(used, cost) in costs do
          for KeyValue(shelter, distance) in distances do
          if not (Set.contains shelter used) then
            Set.add shelter used, cost + distance ]
        |> List.groupBy fst
        |> List.map (fun (used, options) -> used, options |> List.map snd |> List.min)
        |> Map.ofList

    robotDistances
    |> List.fold placeRobot (Map [ (Set.empty, 0) ])
    |> Map.values
    |> Seq.min
    |> int64

let part1 input =
    let regions = parse input
    regions
    |> Array.map calculateRegion
    |> Array.reduce (*)

part1 example
    

// %%
part1 input