#load "../utils.fsx"
open Utils

let input = GetData 11
let example = GetExample 11 1
example

// %%
type Seat = Empty | Occupied
type Vec2 = int*int

let parse input =
    ToGrid input
    |> Map.ofArray
    |> Map.filter (fun _ v -> v <> '.')
    |> Map.map (fun _ _ -> Empty)

parse example

// %%
let neighbours (x,y) = [
        x - 1,y - 1
        x - 1,y + 0
        x - 1,y + 1
        x + 0,y - 1
        x + 0,y + 1
        x + 1,y - 1
        x + 1,y + 0
        x + 1,y + 1
    ]

let seatRule (neighbourMap: Map<Vec2, Vec2 list>) limit (seats : Map<Vec2, Seat>) pos seat =
    let isOccupied pos = Map.tryFind pos seats = Some Occupied
    let occupiedSeats =
        neighbourMap[pos]
        |> List.filter isOccupied
        |> List.length

    match seat with
    | Empty when occupiedSeats = 0 -> Occupied
    | Occupied when occupiedSeats >= limit -> Empty
    | _ -> seat

let assignSeats neighbourMap limit (seats : Map<Vec2, Seat>) =
    Map.map (seatRule neighbourMap limit seats) seats

let rec settle neighbourMap limit seats =
    let next = assignSeats neighbourMap limit seats
    if next = seats then seats
    else settle neighbourMap limit next

let countOccupied (seats : Map<Vec2, Seat>) =
    seats
    |> Map.filter (fun _ v -> v.IsOccupied)
    |> Map.count

let part1 input =
    let seats = parse input
    let neighbourMap = Map.map (fun pos _ -> neighbours pos) seats

    settle neighbourMap 4 seats
    |> countOccupied

part1 example

// %%
part1 input

// %%

let findBounds (seats: Map<Vec2, Seat>) =
    let xs = Map.keys seats |> Seq.map fst |> Seq.toArray
    let ys = Map.keys seats |> Seq.map snd |> Seq.toArray
    Array.min xs, Array.min ys, Array.max xs, Array.max ys

let isOutOfBounds (minX, minY, maxX, maxY) (x,y) =
    x < minX || x > maxX || y < minY || y > maxY

let add (x,y) (dx,dy) = x+dx, y+dy

let directions = neighbours (0,0)

let computeVisibleSeats (seats: Map<Vec2, Seat>) bounds pos =
    let rec loop pos dir =
        let pos = add pos dir
        if isOutOfBounds bounds pos then None
        elif Map.containsKey pos seats then Some pos
        else loop pos dir
    
    List.choose (loop pos) directions


// %%

let part2 input =
    let seats = parse input
    let bounds = findBounds seats
    let visibleSeatMap = Map.map (fun k _ -> computeVisibleSeats seats bounds k) seats

    settle visibleSeatMap 5 seats
    |> countOccupied

part2 example

// %%
part2 input
