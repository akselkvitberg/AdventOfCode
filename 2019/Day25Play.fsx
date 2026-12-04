#load "../utils.fsx"
#load "Intcode.fsx"
open Utils
open Intcode

let toText outputs = outputs |> List.map char |> System.String.Concat

let runToText machine =
    match runUntilBlocked machine with
    | outputs, NeedsInput machine -> toText outputs, machine, false
    | outputs, Halted machine -> toText outputs, machine, true

let send machine (command: string) =
    machine |> addInputs [ for c in command + "\n" -> int64 c ] |> runToText

let rec play history =
    printf "> "

    match System.Console.ReadLine(), history with
    | "undo", _ :: (_ :: _ as rest) ->
        printfn "==== UNDO ===="
        play rest
    | "undo", _ ->
        printfn "==== UNDO ==== (already at start)"
        play history
    | command, current :: _ ->
        let text, machine, gameOver = send current (command.Trim())
        printf $"{text}"

        if gameOver then
            printfn "\n==== END GAME ===="
            printfn "==== RESTARTING FROM HISTORY ===="
            play history
        else
            play (machine :: history)
    | _ -> printfn "exit"

let text, start, _ = GetData 25 |> parse |> create |> runToText
printf "%s" text
play [ start ]
