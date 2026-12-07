#load "../utils.fsx"
open Utils

let input = GetData 7

let example = GetExample 7 1
example

// %%

type Vec2 = int * int
let add (x,y) (dx,dy) = x+dx, y+dy
let between (x1, y1) (x2, y2) = (x1 + x2) / 2, (y1 + y2) / 2

type Instruction =
    | Absolute of string * Vec2
    | Relative of string * Vec2 * string
    | Between  of string * string * string

let parseInstruction instruction =
    match instruction with
    | Regex "(\w+) is at (-?\d+),(-?\d+)" [location; Int x; Int y;] -> Absolute (location, (x,y))
    | Regex "(\w+) is ([\+\-\d]+),([\+\-\d]+) from (\w+)" [location; Int x; Int y; from] -> Relative (location, (x,y), from)
    | Regex "(\w+) is between (\w+) and (\w+)" [location; a;b] -> Between (location, a,b)
    | _ -> failwith instruction

let parse input =
    GetLines input
    |> Array.map parseInstruction
    |> List.ofArray

parse input

// %%
type Queue<'a> = 'a list * 'a list
let newQueue list = list, []
let enqueue item ((fs, bs):Queue<'a>) = item::fs, bs
let rec dequeue queue =
    match queue with
    | [],[] -> None, ([],[])
    | fs, [] -> dequeue ([],List.rev fs)
    | fs, b::bs -> Some b, (fs, bs)

// %%

let tryInstruction (points: Map<string, Vec2>) instruction : Map<string, Vec2> option =
    match instruction with
    | Absolute (location, p) -> Map.add location p points |> Some
    | Relative (location, delta, from) ->
        Map.tryFind from points
        |> Option.map (add delta)
        |> Option.map (fun p -> Map.add location p points)
    | Between (location, a, b) ->
        let posA = Map.tryFind a points
        let posB = Map.tryFind b points
        Option.map2 between posA posB
        |> Option.map (fun p -> Map.add location p points)


let locate target instructions =
    let rec loop (points: Map<string, Vec2>) queue =
        match Map.tryFind target points with
        | Some pos -> pos
        | None ->
            match dequeue queue with
            | Some i, rest ->
                match tryInstruction points i with
                | Some points -> loop points rest
                | None -> loop points (enqueue i rest)
            | None, _ -> failwith $"Could not locate {target}"

    loop Map.empty (newQueue instructions)

parse example |> locate "SHOVEL"

// %%
let part1 input =
    parse input
    |> locate "SHOVEL"
    |> fun (x,y) -> $"{x},{y}" 

part1 example

// %%
part1 input

// %%
#r "nuget: MathNet.Numerics.FSharp"
open MathNet.Numerics.LinearAlgebra
// %%
// Ported from a numpy solution by u/4HbQ

// def parse(line)
let row instruction =
    match instruction with
    | Absolute (n, (x, y)) -> [ n, 1.0 ], (float x, float y)                 // case a,_,_,c:     return eval(c), {a:1}
    | Relative (n, (dx, dy), from) -> [ n, 1.0; from, -1.0 ], (float dx, float dy) // case a,_,c,_,b:   return eval(c), {a:1, b:-1}
    | Between (n, a, b) -> [ n, 2.0; a, -1.0; b, -1.0 ], (0.0, 0.0)           // case a,_,_,b,_,c: return (0,0), {a:2, b:-1, c:-1}

let solve name input =
    let rows = parse input |> List.map row

    // the DataFrame's column names ([*A]) and the lookup [*A].index(name)
    let names = rows |> List.collect (fun (coeffs, _) -> coeffs |> List.map fst) |> List.distinct
    let column = names |> List.mapi (fun i n -> n, i) |> Map.ofList

    // A = pd.DataFrame(A).fillna(0): one row per instruction, one column per name, 0 where missing
    let A = DenseMatrix.zero<float> rows.Length names.Length
    rows |> List.iteri (fun i (coeffs, _) ->
        for n, c in coeffs do A[i, column[n]] <- A[i, column[n]] + c)

    // B, A = zip(*...): B is the right-hand sides, one row of (x, y) per instruction
    let B = DenseMatrix.ofRowList [ for _, (x, y) in rows -> [ x; y ] ]

    // X = np.linalg.lstsq(A, B)[0]: least squares, solved with SVD in both numpy and Math.NET.
    // Not checked: if a name is not determined by the equations, it still gets a value.
    let X = A.Svd().Solve(B)

    // print(*X[[*A].index(i)]) with .round()
    let i = column[name]
    $"{round X[i, 0]},{round X[i, 1]}"

solve "SHOVEL" input

// %%
let part2 input = solve "X" input

part2 input
