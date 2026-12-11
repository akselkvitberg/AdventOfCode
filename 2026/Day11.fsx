#load "../utils.fsx"
open Utils

let input = GetData 11
let example = GetExample 11 1
example

// %%
type Operation = Add of int64 | SubtractFrom of int64
type Condition = Always | LessThan of int64 | GreaterThan of int64
type Instruction = Operation * Condition

let parseOperation line =
    match line with
    | Regex "acc = acc \+ (-?\d+)" [Long value] -> Add value
    | Regex "acc = (-?\d+) \- acc" [Long value] -> SubtractFrom value
    | _ -> failwith line

let parseCondition line =
    match line with
    | Regex "if acc < (-?\d+)" [Long limit] -> LessThan limit
    | Regex "if acc > (-?\d+)" [Long limit] -> GreaterThan limit
    | _ -> Always

let parseLine line : Instruction = parseOperation line, parseCondition line

let parse input = GetLines input |> Array.map parseLine

parse example

// %%

let conditionHolds condition acc =
    match condition with
    | Always -> true
    | LessThan limit -> acc < limit
    | GreaterThan limit -> acc > limit

let apply operation acc =
    match operation with
    | Add value -> acc + value
    | SubtractFrom value -> value - acc

let runInstruction acc (operation, condition) =
    if conditionHolds condition acc then apply operation acc else acc

let run acc instructions =
    Array.fold runInstruction acc instructions

let part1 input =
    parse input
    |> run 2026

part1 example

// %%
part1 input

// %%
// thought process
// start with 2026 - what values can produce 2026 in the end?
// run program backwards, undoing instructions
// op is either run or skipped
// after = before + x -> before = after - x
// after = x - before -> before = x - after
// store values as a range
// question, can we have broken ranges? probably... not? because each range is either within or not...
// no, bad assumption, whenever we have a conditional we can have a range inside the operation (reverse) and outside (skip)
// so either 1 or 2 ranges - each spawn a new process
// could we have no valid ranges? what does that mean?
// perhaps if input range is a range which cannot be reached from the input?
// acc = acc + 10 if acc > 5, cannot produce values between 5 and 15 so if input is 6-15 then 0 ranges    
// low-high tuples

// %%

type Range = int64*int64

// undo applies to whole range, both numbers must shift
let undoOperation operation (low, high) : Range =
    match operation with
    // simple shift
    | Add x -> low - x, high - x
    // subtle difference, this op actually flips range
    // if high = 6 and low = 2 and x = 10
    // acc = x - 6 = 10 - 6 = 4 
    // acc = x - 2 = 10 - 2 = 8
    // so 4 -> 6 and 8 -> 2, high and low swapped
    | SubtractFrom x -> x - high, x - low

let withinCondition condition (low, high) : Range =
    match condition with
    | Always -> (low, high)
    | LessThan y -> (low, min high (y - 1L))
    | GreaterThan y -> (max low (y + 1L), high)

let emptyRange : Range = (1L,0L)
let outsideOfCondition condition (low, high) : Range =
    match condition with
    | Always -> emptyRange
    | LessThan y -> (max low y, high)
    | GreaterThan y -> (low, min high y)

let isValid (low, high) = low <= high

let undoInstruction (operation, condition) range =
    let undone = range |> undoOperation operation |> withinCondition condition
    let keptTheSame = range |> outsideOfCondition condition
    [ undone; keptTheSame ]
    |> List.filter isValid

undoInstruction (Add 10L, LessThan 5L) (13L, 13L) 
//undoInstruction (3L, 3L) (Add -10L, LessThan 5L)

// %%

// needed to reduce search space - ranges could potentially end up overlapping
let mergeRange merged (nextLow, nextHigh as nextRange) =
    match merged with
    | (low, high)::before when nextLow <= high + 1L -> (low, max high nextHigh)::before
    | _ -> nextRange::merged

let merge (ranges: Range list) =
    ranges
    |> List.sort
    |> List.fold mergeRange []
    |> List.rev

merge [ (1L, 3L); (8L, 9L); (2L, 5L) ]

// %%

let undo ranges instruction =
    ranges
    |> List.collect (undoInstruction instruction)
    |> merge

let endRange = (2026L, 2026L)
let part2 input =
    parse input
    |> Array.rev
    |> Array.fold undo [endRange]
    |> List.sumBy (fun (low, high) -> high - low + 1L)

part2 example

// %%
part2 input
