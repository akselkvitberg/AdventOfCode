#load "../utils.fsx"
open Utils

let input = GetData 3
let example = GetExample 3 1
example

// %%
let parse input =
    let trees = PositionsOf '#' input
    let lines = GetLines input
    let width = lines[0].Length
    let height = lines.Length
    trees, width, height

parse example

// %%
let moveSlope (trees, width, height) (dx, dy) =
    let rec move x y count =
        if y >= height then count
        else
            let containsTree = if Set.contains (x,y) trees then 1L else 0L
            move ((x+dx) % width) (y+dy) (count + containsTree)
    move 0 0 0L

let part1 input =
    moveSlope (parse input) (3, 1)

part1 example

// %%
part1 input

// %%
let part2 input =    
    [1,1; 3,1; 5,1; 7,1; 1,2]
    |> List.map (moveSlope (parse input))
    |> List.fold (*) 1L
    
part2 input