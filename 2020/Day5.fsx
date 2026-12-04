#load "../utils.fsx"
open Utils

let input = GetData 5
let example = "FBFBBFFRLR"
input
// %%

//let rec find

let rec partition min max lower upper instructions =
    let half = (max - min) / 2
    match instructions with
    | [] -> max
    | a::rest when a = lower -> partition min (min + half) lower upper rest // lower half ends at the middle
    | a::rest when a = upper -> partition (min + half + 1) max lower upper rest // upper half starts after it

let findSeat line =
    let elements = List.ofSeq line
    let rows = elements[..6]
    let cols = elements[7..]
    partition 0 127 'F' 'B' rows, partition 0 7 'L' 'R' cols

findSeat "BFFFBBFRRR"

// %%
let getSeatId (row, col) = row * 8 + col

findSeat "BFFFBBFRRR" |> getSeatId
// %%

let parse input =
    input |> GetLines |> Array.map (findSeat >> getSeatId)
    
parse input

// %%

let part1 input =
    parse input
    |> Array.max

part1 input

// %%

let part2 input =
    let seats = parse input |> Set.ofArray
    let max = seats |> Set.maxElement
    let min = seats |> Set.minElement
    [min..max]
    |> List.filter (fun i -> Set.contains i seats |> not)
    |> List.find (fun i -> Set.contains (i-1) seats && Set.contains (i+1) seats)

part2 input