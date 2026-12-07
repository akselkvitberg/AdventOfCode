#load "../utils.fsx"
open Utils

let input = GetData 7
let example = GetExample 7 1
example

// %%

let parseContent content =
    match content with
    | Regex "(\d+) (.+) bags?" [Int count; color] -> Some (color, count)
    | _ -> None

let parseLine line =
    let [| outer; contents |] = line |> Split " bags contain "
    let inner = contents |> Split "," |> Array.choose parseContent |> List.ofArray
    outer, inner

let parse input =
    GetLines input
    |> Array.map parseLine
    |> Map.ofArray

parse example

// %%
let directContainers bags color =
    bags
    |> Map.filter (fun _ inner -> inner |> List.exists (fun (c, _) -> c = color))
    |> Map.keys
    |> Set.ofSeq

let rec allContainers bags color =
    let direct = directContainers bags color
    let indirect = direct |> Seq.map (allContainers bags) |> Set.unionMany
    Set.union direct indirect

let part1 input =
    let bags = parse input
    allContainers bags "shiny gold" |> Set.count 

part1 example

    
    

// %%
part1 input

// %%
let rec countInside bags color =
    Map.find color bags
    |> List.sumBy (fun (inner, count) -> count + count * countInside bags inner)

let part2 input =
    let bags = parse input
    countInside bags "shiny gold"
part2 example

// %%
part2 input