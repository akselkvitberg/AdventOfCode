#load "../utils.fsx"
open Utils

let input = GetData 9
let example = GetExample 9 1
example

// %%
let parse input =
    GetLines input |> Array.map int64

// %%

let checkPart1 (array: int64 array) =
    let nr = array[array.Length - 1]
    let numbers = array[.. array.Length - 2]

    // every sum of two numbers at different positions (j starts after i)
    let sums =
        [ for i in 0 .. numbers.Length - 1 do
            for j in i + 1 .. numbers.Length - 1 ->
                numbers[i] + numbers[j] ]

    List.contains nr sums


let part1 input preamble=
    input
    |> parse
    |> Array.windowed (preamble + 1)
    |> Array.find (checkPart1 >> not)
    |> Array.last 

part1 example 5

// %%
part1 input 25

// %%
let part2 input preamble =
    let numbers = parse input
    let target = part1 input preamble
    
    let runningTotal = Array.scan (+) 0L numbers

    let first, last =
        seq {
            for i in 0 .. numbers.Length - 1 do
            for j in i + 1 .. numbers.Length - 1 do
            if runningTotal[j + 1] - runningTotal[i] = target then yield i, j
        }
        |> Seq.head

    let range = numbers[first .. last]
    Array.min range + Array.max range

part2 example 5

// %%
part2 input 25
