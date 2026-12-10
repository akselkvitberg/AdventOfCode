open System.IO
open System.Net
open System.Net.Http
open System
open System.Text.RegularExpressions

let private year = Directory.GetCurrentDirectory() |> Path.GetFileName

let private get (path: string) =
    let token = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "token"))

    let cookies = new CookieContainer()
    cookies.Add(new Cookie("session", token, "/", "adventofcode.com"))

    let handler = new HttpClientHandler()
    handler.CookieContainer <- cookies

    let client = new HttpClient(handler)
    client.BaseAddress <- new Uri "https://adventofcode.com"
    client.GetStringAsync(path).GetAwaiter().GetResult()

/// Read a cached file, or download it once and cache it exactly as received
let private readOrDownload (file: string) (download: unit -> string) =
    if File.Exists file then
        File.ReadAllText file
    else
        let str = download ()
        Directory.CreateDirectory(Path.GetDirectoryName file) |> ignore
        File.WriteAllText(file, str)
        str

/// Puzzle input exactly as served, including leading whitespace and the trailing newline
let GetRawData (day: int) =
    let file = Path.Combine(__SOURCE_DIRECTORY__, string year, "Inputs", $"{day}.txt")
    readOrDownload file (fun () -> get $"/{year}/day/{day}/input")

/// Puzzle input with leading and trailing whitespace trimmed
let GetData (day: int) = (GetRawData day).Trim()

/// Example block number `id` from the puzzle page, exactly as shown
let GetRawExample (day: int) (id: int) =
    let file = Path.Combine(__SOURCE_DIRECTORY__, string year, "Examples", $"{day}-{id}.txt")

    readOrDownload file (fun () ->
        let html = get $"/{year}/day/{day}"
        let pattern = @"<pre><code>(.*?)</code></pre>"
        let matches = Regex.Matches(html, pattern, RegexOptions.Singleline)
        // examples often highlight parts with <em>; drop all tags, keep the text
        Regex.Replace(matches[id - 1].Groups[1].Value, "<[^>]+>", "")
        |> WebUtility.HtmlDecode)

/// Example block number `id` from the puzzle page, trimmed
let GetExample (day: int) (id: int) = (GetRawExample day id).Trim()

/// Split a string by a character, removing empty entries
let Split (character: string) (input: string) =
    input.Split(character, StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

/// Split input into lines, removing empty entries
let GetLines (input: string) =
    input.Trim().Split([| "\n"; "\r\n" |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

/// Split input into lines exactly as they are: no trimming, empty lines kept.
/// Only the trailing newline(s) at the end of the input are dropped.
let GetRawLines (input: string) =
    input.TrimEnd('\r', '\n').Split([| "\r\n"; "\n" |], StringSplitOptions.None)

/// Split input into blocks separated by double newlines
let GetBlocks (input: string) =
    input
        .Trim()
        .Split([| "\n\n"; "\r\n\r\n" |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

/// Convert string to lowercase
let ToLower (input: string) = input.ToLower()

/// Convert string to uppercase
let ToUpper (input: string) = input.ToUpper()

/// Convert character to integer (0-9)
let charToInt (c: char) = int c - int '0'
let charToInt64 (c: char) = int64 c - int64 '0'
let charToLower = System.Char.ToLower 
let intToChar i = '0' + char i

/// Active pattern for regex matching that returns capture groups
let (|Regex|_|) pattern input =
    let m = Regex.Match(input, pattern)

    if m.Success then
        Some(List.tail [ for g in m.Groups -> g.Value ])
    else
        None

/// Active pattern for regex matching that returns capture groups and the match object
let (|RegexEx|_|) pattern input =
    let m = Regex.Match(input, pattern)

    if m.Success then
        Some(List.tail [ for g in m.Groups -> g.Value ], m)
    else
        None

/// Active pattern for parsing integers
let (|Int|_|) (str: string) =
    match Int32.TryParse str with
    | true, value -> Some value
    | _ -> None

/// Active pattern for parsing unsigned integers
let (|UInt|_|) (str: string) =
    match UInt32.TryParse str with
    | true, value -> Some value
    | _ -> None

/// Active pattern for parsing long integers
let (|Long|_|) (str: string) =
    match Int64.TryParse str with
    | true, value -> Some value
    | _ -> None

/// Active pattern for parsing unsigned long integers
let (|ULong|_|) (str: string) =
    match UInt64.TryParse str with
    | true, value -> Some value
    | _ -> None

/// Active pattern for splitting string by spaces and converting to int array
let (|IntArray|) list = list |> Split " " |> Array.map int

/// Active pattern for splitting string by spaces and converting to long array
let (|LongArray|) list = list |> Split " " |> Array.map int64

/// Active pattern for splitting string by specified character into array
let (|SplitArray|) character list = list |> Split character

/// Active pattern for splitting string by specified character into list
let (|SplitList|) character list = list |> Split character |> List.ofArray

/// Replace text in a string
let Replace (string: string) (oldValue: string) (newValue: string) = string.Replace(oldValue, newValue)

/// Replace text using regex pattern
let RegexReplace pattern (replacement: string) input =
    let regex = new Regex(pattern)
    regex.Replace(input, replacement)

/// Get first regex match groups as list
let Match pattern input =
    let m = Regex.Match(input, pattern)

    if m.Success then
        List.tail [ for g in m.Groups -> g.Value ]
    else
        []

/// Get all regex matches as flattened list of capture groups
let Matches pattern input =
    let m = Regex.Matches(input, pattern)

    m
    |> Seq.collect (fun x ->
        x.Groups
        |> Seq.collect (fun y -> y.Captures |> Seq.map (fun z -> z.Value))
        |> Seq.skip 1
        |> Seq.toList)
    |> Seq.toList

/// Convert a string into a 2D array of ((x, y), char)
let ToGrid (input: string) =
    input
    |> GetRawLines
    |> Array.mapi (fun y line ->
        line
        |> Seq.mapi (fun x c -> ((x, y), c))
        |> Seq.toArray)
    |> Array.concat

/// Set of (x, y) positions where the input has the given character
let filterGrid (c:char) (grid: ((int * int) * char) array) =
    set [ for pos, ch in grid do if ch = c then pos ]

let PositionsOf (c: char) (input: string) =
    ToGrid input |> filterGrid c


let toArray2D (input: string) =
    let lines = GetLines input
    let height = lines.Length
    let width = lines.[0].Length
    Array2D.init height width (fun y x -> lines.[y].[x])

let allPermutations list =
    let rec permutations (input: 'a list) =
        seq {
            match input with
            | [] -> yield [] // Base case: the only permutation of an empty list is an empty list
            | head :: tail ->
                // For each permutation of the tail
                for tailPerm in permutations tail do
                    // Insert the head into every possible position of the tail permutation
                    for i in 0..List.length tailPerm do
                        yield List.take i tailPerm @ [head] @ List.skip i tailPerm
        }
    list
    |> Seq.toList
    |> permutations

let allCombinations list =
    let rec combinations remaining =
        seq {
            match remaining with
            | [] -> ()
            | head :: tail ->
                yield [head]
                yield! combinations tail
                for combo in combinations tail do
                    yield head :: combo
        }
    list
    |> Seq.toList
    |> combinations