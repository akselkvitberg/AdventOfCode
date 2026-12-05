#load "../utils.fsx"
open Utils

let input = GetData 5
let example = GetExample 5 1
example

// %%

type Button = int -> int

let octal (n:int) =
    System.Convert.ToString(n, 8) |> int

let replace value (fromDigit:string) toDigit =
    Replace (string value) fromDigit toDigit |> int

let parseButton button value =
    match button with
    | Regex "\[(\d)\]" [Int d] -> value * 10 + d
    | Regex "\[\*(\d)\]" [Int d] -> value * d
    | Regex "\[/(\d)\]" [Int d] -> value / d
    | Regex "\[(\d)->(\d)\]" [a; b] -> replace value a b
    | "[oct]" -> octal value
    | "[bksp]" -> value / 10
    | _ -> failwith button

let parse input=
    Split " " input
    |> Array.map parseButton

parse example
|> Array.map (fun f -> f 4)

// %%

let tryAll buttons value = buttons |> Array.map (fun b -> b value)

let step buttons (seen, frontier) =
    let next = frontier |> Seq.collect (tryAll buttons) |> Set.ofSeq
    Set.union seen next, Set.difference next seen

let reachable buttons =
    Seq.unfold (fun state -> Some(state, step buttons state)) (Set.singleton 0, Set.singleton 0)
    |> Seq.takeWhile (snd >> Set.isEmpty >> not)
    |> Seq.map fst

let part1 input =
    parse input
    |> reachable
    |> Seq.truncate 4
    |> Seq.last
    |> Seq.sum

part1 example

// %%
part1 input

// %%

// no depth limit - pressing a button that takes it above 9999 does nothing - dropping it from frontier
let limit (button:Button) : Button =
    fun value ->
        let result = button value
        if result > 9999 then value else result
        
let part2 input =
    parse input
    |> Array.map limit
    |> reachable
    |> Seq.last
    |> Seq.sum
    
part2 example

// %%
part2 input