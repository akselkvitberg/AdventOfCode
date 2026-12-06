#load "../utils.fsx"
open Utils

let input = GetData 6

let example = GetExample 6 1
example

// %%

let parseLine line =
    let [|Int light; connections|] = Split "-" line
    Split "," connections
    |> Array.map int
    |> Array.collect (fun c -> [|light,c; c,light|])

let parse input : Map<int, Set<int>> =
    input
    |> GetLines
    |> Array.collect parseLine
    |> Array.groupBy fst
    |> Array.map (fun (k, pairs) -> k, pairs |> Array.map snd |> Set.ofArray)
    |> Map.ofArray

parse example
   

// %%
let buildGrid edgeMap =
    let size = Map.count edgeMap |> float |> sqrt |> int
    let isBorder light = Map.find light edgeMap |> Set.count < 4
    let corner = edgeMap |> Map.findKey (fun _ s -> s.Count = 2)

    let coords = [ for y in 0 .. size - 1 do for x in 0 .. size - 1 -> x, y ]

    let step (grid, placed) (x, y) =
        let remainingEdges p =
            grid
            |> Map.tryFind p
            |> Option.map (fun light -> Set.difference edgeMap[light] placed)

        let light =
            match [ remainingEdges (x - 1, y); remainingEdges (x, y - 1) ] |> List.choose id with
            | [] -> corner
            | sets ->
                let candidates = Set.intersectMany sets
                if candidates.Count = 1 then Seq.exactlyOne candidates
                else candidates |> Seq.find isBorder

        Map.add (x, y) light grid, Set.add light placed

    coords
    |> List.fold step (Map.empty, Set.empty)
    |> fst

let part1 input =
    let grid = input |> parse |> buildGrid
    let (x,_),_ = grid |> Map.maxKeyValue
    let middle = x / 2
    grid[middle,middle]
    
part1 example

// %%
part1 input

// %%
let rotate (x, y) = -y, x
let mirror (x, y) = -x, y

let rotations = [ id; rotate; rotate >> rotate; rotate >> rotate >> rotate ]
let transforms = rotations @ (rotations |> List.map (fun r -> mirror >> r))

transforms |> List.map (fun f -> f (2, 1))

// %%

let flipMap =
    Map.toSeq
    >> Seq.map (fun (k,v) -> v,k)
    >> Map.ofSeq

let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2
let sub (x1, x2) (x3, x4) = x1 - x3, x2 - x4

// 1. for each transform, add a translate step by:
    // a. transform light 1
    // b. translate light 1 to correct position by a delta
// 3. apply the transform to light 2 and 3
// 4. if light 2 and 3 is in position, transform is correct
// 5. apply transform to light 2026

let part2 (target1, target2, target3) light input =
    let positions = parse input |> buildGrid |> flipMap
    
    let addTranslate f =
        let moved1 = f positions[1]
        let delta = sub target1 moved1
        f >> add delta

    let transforms = transforms |> List.map addTranslate
    
    let isCorrect f = f positions[2] = target2 && f positions[3] = target3

    let transform = transforms |> List.find isCorrect
    let x, y = transform positions[light]
    $"{x},{y}"

part2 ((11, 20), (10, 22), (12, 20)) 7 example

// %%
part2 ((47, 30), (29, 59), (56, 35)) 2026 input