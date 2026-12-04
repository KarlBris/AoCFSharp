namespace AoC2026

open AoC.Utils

module Day04 =

    let parseInput (input: string) : char array array =
        input
        |> lines
        |> Array.map Array.ofSeq

    let trimIllegibleFront (barcode: char array) : char array =
        let firstCharIndex = barcode |> Array.findIndex (fun c -> c <> '?')

        barcode[firstCharIndex..]

    let trimIllegible (barcode: char array) : char array =
        if barcode |> Array.forall (fun c -> c = '?') then
            [||]
        else
            barcode |> Array.rev |> trimIllegibleFront |> Array.rev |> trimIllegibleFront

    let rec combine (acc: char list) (pairs: (char * char) list) : char list option =
        match pairs with
        | [] -> acc |> List.rev |> Some
        | (a, b) :: ps ->
            if a = b || a = '?' || b = '?' then
                let elementToAdd = if a = '?' then b else a

                let newAcc = elementToAdd :: acc
                combine newAcc ps
            else
                None

    let rec combineBig (acc: char array) (parts: char array list) : char array option =
        match parts with
        | [] -> Some acc
        | part :: ps ->
            let partPadded =
                if part.Length < acc.Length then
                    let missing = acc.Length - part.Length
                    let padding = Array.replicate missing '?'

                    Array.append part padding
                else
                    part

            let combinedMaybe = Array.zip acc partPadded |> List.ofArray |> combine []

            match combinedMaybe with
            | None -> None
            | Some value -> combineBig (Array.ofList value) ps

    let rec checkLoops (length: int) (barcode: char array) : int =
        if length = barcode.Length then
            length
        else
            let loopingPart = barcode |> Array.take length

            let partsToLoopOver =
                barcode |> Array.chunkBySize length |> Array.tail |> List.ofArray

            match combineBig loopingPart partsToLoopOver with
            | None -> checkLoops (length + 1) barcode
            | Some value -> value.Length

    let loopBarcode (barcode: char array) : int =
        if barcode.Length = 0 then 1 else checkLoops 1 barcode

    let calculateCost (barcode: char array) : int = barcode |> trimIllegible |> loopBarcode

    let part1 (input: string) : string =
        input |> parseInput |> Array.map calculateCost |> Array.sum |> string

    let part2 (input: string) : string =
        input |> parseInput |> Array.concat |> calculateCost |> string
