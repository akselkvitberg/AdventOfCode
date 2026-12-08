#load "../utils.fsx"
open Utils

let input = GetData 8
let example = GetExample 8 1
example

// %%
let parse input =
    let [|l1;l2;l3|] = GetLines input
    let seed = l1[6..]
    let start = l2[15..] |> int
    let length = l3[16..] |> int
    seed, start, length

parse example

// %%

let extend (password:char array) (n:int) =
    let copied = password[n..2*n] |> Array.rev
    Array.append password copied

extend ("abcde" |> Seq.toArray) 0
|> fun y -> extend y 1
|> fun y -> extend y 2
|> fun y -> extend y 3

// %%

let rec extendPassword (seed:string, start, length) =
    let needed = start + length - 1
    let rec extendUntil password step =
        let password = extend password step
        if password.Length >= needed then password
        else extendUntil password (step+1)
    let passwordSeed = extendUntil (seed |> Seq.toArray) 0
    passwordSeed[start-1..(start + length - 2)]
    |> System.String

let part1 input =
    parse input
    |> extendPassword
    
part1 example

// %%
part1 input

// %%

let lengthAfter seedLength steps = seedLength + steps * (steps + 1L) / 2L

let findStepThatAddedPos seedLength pos =
    seq { 0L .. pos }
    |> Seq.find (fun step -> pos < lengthAfter seedLength step)

let findOriginOfCharAt seedLength pos =
    let step = findStepThatAddedPos seedLength pos
    let offset = pos - lengthAfter seedLength (step - 1L)
    2L * step - 2L - offset

findOriginOfCharAt 5L 59L

// %%

let part2 input =
    let seed, start, length = parse input
    let seedLength = int64 seed.Length
    let start = int64 start + 100000000000000L
 
    let rec charAt pos =
        if pos < seedLength then seed[int pos]
        else charAt (findOriginOfCharAt seedLength pos)

    [| for i in 0L .. int64 length - 1L -> charAt (start - 1L + i) |]
    |> System.String

part2 example

// %%
part2 input
