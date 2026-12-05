namespace AoC2026

open System
open AoC.Utils

module Day05 =

    type Instruction =
        | Push of int
        | Multiply of int
        | Divide of int
        | Replace of (int * int)
        | Octal
        | Backspace

    let makeInstruction (input: string) : Instruction =
        let first = input |> Seq.head

        if first = '*' then
            input.Substring 1 |> int |> Multiply
        elif first = '/' then
            input.Substring 1 |> int |> Divide
        elif input.Contains '>' then
            let first = input.Substring(0, 1) |> int
            let second = input.Substring(3, 1) |> int
            Replace(first, second)
        elif input = "oct" then
            Octal
        elif input = "bksp" then
            Backspace
        else
            input |> int |> Push

    let parseInput (input: string) : Instruction array =
        input
        |> words
        |> Array.map (fun s -> makeInstruction (s.Substring(1, s.Length - 2)))

    let fromDisplay (display: int array) : int =
        display |> Array.map string |> String.concat "" |> int

    let toDisplay (num: int) : int array =
        num |> string |> Seq.map (Char.toInt) |> Array.ofSeq

    let executeInstruction (display: int array) (instruction: Instruction) : int array =
        let oldDisplay = display

        let newDisplay =
            match instruction with
            | Push i ->
                if display = [| 0 |] then
                    [| i |]
                else
                    Array.append display [| i |]
            | Multiply i -> display |> fromDisplay |> (fun n -> n * i) |> toDisplay
            | Divide i -> display |> fromDisplay |> (fun n -> n / i) |> toDisplay
            | Replace(a, b) -> display |> Array.map (fun n -> if n = a then b else n)
            | Octal -> $"%o{display |> fromDisplay}" |> int |> toDisplay
            | Backspace ->
                if display.Length = 1 then
                    [| 0 |]
                else
                    let result = display[.. (display.Length - 2)]

                    result

        if newDisplay.Length > 4 then oldDisplay else newDisplay

    let deepenInstructions (allInstructions: Instruction array) (iss: Instruction array) : Instruction array array =
        allInstructions |> Array.map (fun i -> Array.append iss [| i |])

    let threeUp allInstructions =
        let ones = allInstructions |> Array.map Array.singleton
        let twos = ones |> Array.map (deepenInstructions allInstructions) |> Array.concat
        let threes = twos |> Array.map (deepenInstructions allInstructions) |> Array.concat
        Array.concat [| ones; twos; threes |]

    let part1 (input: string) : string =
        input
        |> parseInput
        |> threeUp
        |> Array.map (fun instructionSequence ->
            instructionSequence |> Array.fold executeInstruction [| 0 |] |> fromDisplay)
        |> Set.ofArray
        |> Set.toArray
        |> Array.sum
        |> string

    let rec findSteadyState (state: int array) (allInstructions: Instruction array) : int array =
        let newState =
            state
            |> Array.map (fun startValue ->
                allInstructions
                |> Array.map (executeInstruction (toDisplay startValue))
                |> Array.map fromDisplay)
            |> Array.concat
            |> Set.ofArray
            |> Set.toArray

        if newState = state then
            state
        else
            findSteadyState newState allInstructions

    let part2 (input: string) : string =
        let instructions = input |> parseInput

        findSteadyState [| 0 |] instructions |> Array.sum |> string
