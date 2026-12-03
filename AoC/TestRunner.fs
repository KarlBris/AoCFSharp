namespace AoC

open System.IO
open System.Diagnostics
open System

module TestRunner =

    let getInput day =
        let filename = Path.Combine [|".."; ".."; ".."; "inputs"; $"input_day{day}.txt"|]

        if File.Exists filename then
            filename
            |> File.ReadAllText
            |> String.filter (fun c -> c <> '\r')
            |> _.Trim()
        else
            failwith $"Input file {filename} not found"

    let makeComparison (expectedResults: string []) (results: string []) =
        Array.zip results expectedResults
        |> Array.map (fun (r, e) -> (r, e, r = e))

    let printStatus ((res, expectedRes, success): string * string * bool) =
        printfn "%s! Got %s, expected %s." (if success then "Success" else "Failure") res expectedRes

    let formatTime (span: TimeSpan) : string =
        $"{span.Hours} Hours, {span.Minutes} Minutes, {span.Seconds} Seconds, {span.Milliseconds}.{span.Microseconds} Milliseconds"

    let run (examples: string []) expectedResults realInput (func: string -> string) title =
        printfn title
        printn (examples = null)
        if examples.Length = 0 then
            printfn "No examples found, running the real input..."
        else
            printfn "Running and verifying examples before the real input..."

        let resultList =
            examples
            |> Array.map func
            |> makeComparison expectedResults

        resultList |> Array.map printStatus |> ignore

        let examplesSuccessful =
            resultList
            |> Array.fold (fun b1 (_, _, b2) -> b1 && b2) true

        if examplesSuccessful then
            printfn "All examples were successful, running the real input..."
            let timer = Stopwatch()
            timer.Start()
            printfn $"Result from real input: %s{func realInput}"
            timer.Stop()
            printfn $"Time elapsed: {formatTime timer.Elapsed}"
            printfn $"Time elapsed: %A{timer.Elapsed}"
        else
            printfn "Some examples were not successful. PLEASE DO BETTER"

        printfn ""
