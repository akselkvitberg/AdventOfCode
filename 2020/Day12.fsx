#load "../utils.fsx"
open Utils

let input = GetData 12
let example = GetExample 12 1
example

// %%

type Vec2 = int*int

let parseInstruction = function
    Regex "(\w)(\d+)" [i; Int dir] -> i, dir

// parse each instruction into 
let processInstruction ((x,y as pos), (dx,dy as dir)) instruction =
    match parseInstruction instruction with
    | "N", i -> (x, y - i),dir
    | "S", i -> (x, y + i),dir
    | "E", i -> (x + i, y), dir
    | "W", i -> (x - i, y), dir
    // y points down (north is -y), so a right turn is (dx, dy) -> (-dy, dx)
    | "R", 90 | "L", 270 -> pos, (-dy, dx)
    | "R", 180 | "L", 180 -> pos, (-dx, -dy)
    | "R", 270 | "L", 90 -> pos, (dy, -dx)
    | "F", i -> (x + dx * i, y + dy * i), dir
    | _ -> failwith instruction

// %%
let part1 input =
    let (x,y), _ =
        GetLines input
        |> Array.fold processInstruction ((0,0), (1,0))
    
    abs x + abs y

part1 example

// %%
part1 input

// %%
let processWaypointInstruction ((x,y as pos), (wx,wy as waypoint)) instruction =
    match parseInstruction instruction with
    | "N", i -> pos, (wx, wy - i)
    | "S", i -> pos, (wx, wy + i)
    | "E", i -> pos, (wx + i, wy)
    | "W", i -> pos, (wx - i, wy)
    | "R", 90 | "L", 270 -> pos, (-wy, wx)
    | "R", 180 | "L", 180 -> pos, (-wx, -wy)
    | "R", 270 | "L", 90 -> pos, (wy, -wx)
    | "F", i -> (x + wx * i, y + wy * i), waypoint
    | _ -> failwith instruction

// %%
let part2 input =
    let (x,y), _ =
        GetLines input
        |> Array.fold processWaypointInstruction ((0,0), (10,-1))
    
    abs x + abs y

part2 example

// %%
part2 input