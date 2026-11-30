#load "../utils.fsx"
open Utils

let input = GetData 22

input
// %%

type Technique = NewStack | Cut of int | DealIncrement of int

let parseInstruction instruction =
    match instruction with
    | "deal into new stack" -> NewStack
    | Regex "cut (.+)" [Int n] -> Cut n
    | Regex "increment (.+)" [Int n] -> DealIncrement n
    | _ -> failwith instruction 

let parse input =
    GetLines input |> Array.map parseInstruction

parse input

// %%
let inline (%%) x m = ((x % m) + m) % m
let shuffle deckSize pos instruction =
    match instruction with
    | NewStack -> deckSize - 1 - pos
    | Cut n -> (pos - n) %% deckSize
    | DealIncrement n -> (n * pos) %% deckSize

shuffle 10007 2019 NewStack

// %%
let part1 input =
    let steps = parse input
    Array.fold (shuffle 10007) 2019 steps

part1 input

// %%
// generalize
// p -> (a * p + b) % deckSize
// fold i1 i2 -> a1 * a2 % deckSize, ((a2 * b1) + b2) % deckSize
// 

// new stack: reverse deck - a: -1, b: deckSize - 1
// cut n: a: 1, b: -n
// increment n: a: n, b = 0 
let toLinearOperations (n: bigint) technique =
    match technique with
    | NewStack -> -1I, n - 1I
    | Cut n -> 1I, -(bigint n)
    | DealIncrement n -> bigint n, 0I

let combine (deckSize: bigint) (a1, b1) (a2, b2) =
    (a1 * a2) %% deckSize, (a2 * b1 + b2) %% deckSize

let linearShuffle deckSize steps =
    let doNothing = (1I, 0I)
    steps
    |> Array.map (toLinearOperations deckSize)
    |> Array.fold (combine deckSize) doNothing

let rec repeat n f (k: bigint) =
    if k = 0I then 1I, 0I
    elif k % 2I = 0I then repeat n (combine n f f) (k / 2I)
    else combine n f (repeat n f (k - 1I))

parse input
|> linearShuffle 10007I
|> fun (a, b) -> (a * 2019I + b) %% 10007I

// %%
let part2 input =
    let n = 119315717514047I
    let a, b = parse input |> linearShuffle n |> fun f -> repeat n f 101741582076661I

    let inverseA = System.Numerics.BigInteger.ModPow(a, n - 2I, n)
    ((2020I - b) * inverseA) %% n

part2 input

// %%
