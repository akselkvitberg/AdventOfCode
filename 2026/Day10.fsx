#load "../utils.fsx"
open Utils

let input = GetData 10
let example = GetExample 10 1
example

// %%

type Vec2 = int * int
type Paths = Set<Vec2>
type Region = { Paths: Set<Vec2>; Robots: Vec2 list; Shelters: Set<Vec2>; }

let parseRegion region : Region =
    let grid = region |> ToGrid
    let robots = filterGrid '@' grid
    let shelters = filterGrid 'S' grid
    let paths = filterGrid '.' grid
    {
        Paths = [ paths; shelters; robots] |> Set.unionMany
        Robots = robots |> Set.toList
        Shelters = shelters
    }

let parse input =
    GetBlocks input |> Array.map parseRegion
    
parse example

// %%
let neighbours (x, y) = [ x + 1, y; x - 1, y; x, y + 1; x, y - 1 ]

let bfs region start =
    let isPath pos = Set.contains pos region.Paths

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

// %%
let calculateRegion region =
    let isShelter pos = Set.contains pos region.Shelters
    let robotDistances =
        region.Robots
        |> List.map (fun r -> bfs region r |> Map.filter (fun pos _ -> isShelter pos))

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
// %%

let shelterDistances region (robot:Vec2) =
    let shelter = bfs region robot |> Map.keys |> Set.ofSeq |> Set.intersect region.Shelters |> Seq.exactlyOne
    bfs region shelter
    
shelterDistances (parse example).[0] (1,1)

// %%

let search region distancesToShelter robotStarts =
    let directions = [ (0, -1); (0, 1); (-1, 0); (1, 0) ]
    
    let move (x, y) (dx, dy) =
        let next = x + dx, y + dy
        if Set.contains next region.Paths then next else (x, y)
    
    let step robots dir = robots |> List.map (fun pos -> move pos dir)
    
    let minStepsNeeded robots =
         List.map2 (fun (distances: Map<Vec2, int>) pos -> distances[pos]) distancesToShelter robots
         |> List.max
    
    let rec loop expanded queue =
        // (priority: steps taken + minimum steps needed from these positions)
        let (_, steps, robots) as best = Set.minElement queue
        let queue = Set.remove best queue
        
        if minStepsNeeded robots = 0 then steps // all robots in shelter
        elif Set.contains robots expanded then loop expanded queue
        else
            directions
            |> List.map (step robots)
            |> List.fold (fun queue next -> Set.add (steps + 1 + minStepsNeeded next, steps + 1, next) queue) queue
            |> loop (Set.add robots expanded)

    loop Set.empty (set [ (minStepsNeeded robotStarts, 0, robotStarts) ]) 

let fewestInstructions (region: Region) : int64 =
    let distancesToShelter = region.Robots |> List.map (shelterDistances region)
    search region distancesToShelter region.Robots
    |> int64

let part2 input =
    parse input
    |> Array.map fewestInstructions
    |> Array.reduce (*)

part2 example

// %%
part2 input