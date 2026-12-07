namespace AoC2026

open System
open AoC.Utils

module Day07 =

    type Instruction =
        | Exact of (string * Position)
        | Relative of (string * Position * string)
        | Between of (string * string * string)
        | Extrapolated of (string * string * string) // a is the same distance again from b to c?

    let makeInstruction (instructionLine: string) : Instruction =
        let instructionWords = instructionLine |> words

        let thisName = instructionWords[0]

        let third = instructionWords[2]

        if third = "at" then
            let position = instructionWords[3] |> commas |> Array.map int |> twoArrayToTuple
            Exact(thisName, position)
        elif third = "between" then
            //Between
            let oneName = instructionWords[3]
            let otherName = instructionWords[5]
            Between(thisName, oneName, otherName)
        else
            //relative
            let offset = instructionWords[2] |> commas |> Array.map int |> twoArrayToTuple
            let otherName = instructionWords[4]
            Relative(thisName, offset, otherName)

    let parseInput (input: string) : Instruction array =
        input |> lines |> Array.map makeInstruction

    let placeInstruction
        (map: Map<string, Position>)
        (instruction: Instruction)
        : (Map<string, Position> * Instruction option) =
        match instruction with
        | Exact(a, pos) -> (map |> Map.add a pos, None)
        | Relative(this, offset, other) ->
            match map |> Map.tryFind other with
            | None -> (map, Some instruction)
            | Some pos -> (map |> Map.add this (addPos pos offset), None)
        | Between(this, a, b) ->
            let aPos = map |> Map.tryFind a
            let bPos = map |> Map.tryFind b

            match (aPos, bPos) with
            | Some(aX, aY), Some(bX, bY) ->

                let middlePos = ((aX - bX) / 2, (aY - bY) / 2)
                (map |> Map.add this (addPos middlePos (bX, bY)), None)

            | _ -> (map, Some instruction)
        | Extrapolated(this, b, c) ->
            let bPosMaybe = map |> Map.tryFind b
            let cPosMaybe = map |> Map.tryFind c

            match (bPosMaybe, cPosMaybe) with
            | Some bPos, Some cPos ->
                let offset = subtractPos cPos bPos
                (map |> Map.add this (addPos cPos offset), None)
            | _ -> (map, Some instruction)


    let rec placeInstructions (map: Map<string, Position>) (instructions: Instruction array) : Map<string, Position> =

        let (resultMap, resultRest) =
            instructions
            |> Array.fold
                (fun (map, rest) instruction ->
                    let (newMap, restInstruction) = placeInstruction map instruction

                    let newRest =
                        match restInstruction with
                        | None -> rest
                        | Some value -> value :: rest

                    (newMap, newRest))
                (map, [])

        if resultRest.Length = instructions.Length then
            map
        else
            placeInstructions resultMap (resultRest |> Array.ofList)


    let mirrorRelatives (instructions: Instruction array) : Instruction array =
        instructions
        |> Array.collect (fun i ->
            match i with
            | Exact _ -> [| i |]
            | Relative(a, offset, b) -> [| i; Relative(b, subtractPos (0, 0) offset, a) |]
            | Between(a, b, c) -> [| i; (Extrapolated(c, b, a)); (Extrapolated(b, c, a)) |])

    let part1 (input: string) : string =
        let foo = input |> parseInput |> mirrorRelatives

        let huh = foo |> placeInstructions Map.empty

        huh["SHOVEL"] |> (fun (x, y) -> $"{x},{y}")

    let printMap ((maxX, maxY): Position) (map: Map<Position, char>) : string =
        [| 0..maxY |]
        |> Array.map (fun y ->
            [| 0..maxX |]
            |> Array.map (fun x -> map |> Map.tryFind (x, y) |> Option.defaultValue ' ')
            |> String
            |> (fun s -> $"%A{s}"))
        |> String.concat "\n"

    let printMapAutoBounds (map: Map<Position, char>) : string =
        let positions = map |> Map.toArray |> Array.map fst

        let max = (positions |> Array.maxBy fst |> fst, positions |> Array.maxBy snd |> snd)

        printMap max map

    let part2 (input: string) : string =
        let foo = input |> parseInput

        let bar = foo |> mirrorRelatives

        let huh = bar |> placeInstructions Map.empty

        let values = huh |> Map.values

        let minX = values |> Seq.minBy fst |> fst
        let minY = values |> Seq.minBy snd |> snd


        let resizeFactor = 10

        let fuckedUp =
            huh
            |> Map.toArray
            |> Array.map (fun (_, b) ->
                let (newX, newY) = (subtractPos b (minX, minY))
                ((newX / resizeFactor, newY / resizeFactor), '#'))
            |> Array.groupBy fst
            |> Array.map (fun (a, b) -> a, b.Length)
            |> Array.sortByDescending snd


        let fuckedUpMore =
            huh
            |> Map.toArray
            |> Array.map (fun (a, b) -> (b, a))
            |> Array.groupBy fst
            |> Array.sortByDescending (fun (_, a) -> a.Length)

        let invertedHuh =
            huh
            |> Map.toArray
            |> Array.map (fun (_, b) ->
                let (newX, newY) = (subtractPos b (minX, minY))
                ((newX / resizeFactor, newY / resizeFactor), '#'))
            |> Array.distinctBy fst
            |> Map.ofArray

        let lololol = printMapAutoBounds invertedHuh

        huh["X"] |> (fun (x, y) -> $"{x},{y}")
