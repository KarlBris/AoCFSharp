namespace AoC2026

open AoC.Utils

module Day04 =

    let parseInput (input: string) : char option array array =
        input
        |> lines
        |> Array.map Array.ofSeq
        |> Array.map (Array.map (fun c -> if c = '?' then None else Some c))

    let trimIllegibleFront (barcode: char option array) : char option array =
        let firstCharIndex = barcode |> Array.findIndex (fun c -> c <> None)

        barcode[firstCharIndex..]

    let trimIllegible (barcode: char option array) : char option array =
        if barcode |> Array.forall _.IsNone then
            [||]
        else
            barcode |> Array.rev |> trimIllegibleFront |> Array.rev |> trimIllegibleFront

    let rec combine (acc: char option list) (pairs: (char option * char option) list) : char option list option =
        match pairs with
        | [] -> acc |> List.rev |> Some
        | (a, b) :: ps ->
            if a = b || a.IsNone || b.IsNone then
                let elementToAdd = if a.IsNone then b else a

                let newAcc = elementToAdd :: acc
                combine newAcc ps
            else
                None

    let rec combineBig (acc: char option array) (parts: char option array list) : char option array option =
        match parts with
        | [] -> Some acc
        | part :: ps ->
            let partPadded =
                if part.Length < acc.Length then
                    let missing = acc.Length - part.Length
                    let padding = Array.replicate missing None

                    Array.append part padding
                else
                    part

            let combinedMaybe = Array.zip acc partPadded |> List.ofArray |> combine []

            match combinedMaybe with
            | None -> None
            | Some value -> combineBig (Array.ofList value) ps

    let rec checkLoops (length: int) (barcode: char option array) : int =
        if length = barcode.Length then
            length
        else
            let loopingPart = barcode |> Array.take length

            let partsToLoopOver =
                barcode |> Array.chunkBySize length |> Array.tail |> List.ofArray

            match combineBig loopingPart partsToLoopOver with
            | None -> checkLoops (length + 1) barcode
            | Some value -> value.Length

    let loopBarcode (barcode: char option array) : int =
        if barcode.Length = 0 then 1 else checkLoops 1 barcode

    let calculateCost (barcode: char option array) : int = barcode |> trimIllegible |> loopBarcode

    let part1 (input: string) : string =
        input |> parseInput |> Array.map calculateCost |> Array.sum |> string

    let part2 (input: string) : string =
        input |> parseInput |> Array.concat |> calculateCost |> string
