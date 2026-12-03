#load "../utils.fsx"
open Utils

let input = GetData 3
let examples = [1..10] |> List.map (GetExample 3) |> List.map (fun x->x.Replace("<em>", "").Replace("</em>", ""))
examples

// %%
let parse input =
    PositionsOf '#' input
parse examples[4]

// %%
let rec pairs list =
    match list with
    | [] -> []
    | x :: rest -> [ for y in rest -> x, y ] @ pairs rest

let delta (x1,y1) (x2,y2) = (x2 - x1), (y2 - y1)
let rotate (dx,dy)= dy, -dx
let add (x,y) (dx,dy) = x + dx, y + dy
let isGridAligned ((_,y1), (_, y2)) = y1 = y2

let isSquareStart (t1, t2) =
    let vx, vy = delta t1 t2
    vx > 0 && vy >= 0

let isSquare trees (t1, t2) =
    let p = delta t1 t2 |> rotate
    Set.contains (add t1 p) trees && Set.contains (add t2 p) trees

let findSquares keep trees =
    trees
    |> Set.toList
    |> pairs
    |> Seq.filter isSquareStart
    |> Seq.filter keep
    |> Seq.filter (isSquare trees)
    |> Seq.length

let part1 input =
    parse input |> findSquares isGridAligned

examples |> List.map part1

// %%
part1 input

// %%
let part2 input =
    parse input |> findSquares (fun _ -> true)

examples |> List.map part2

// %%
part2 input