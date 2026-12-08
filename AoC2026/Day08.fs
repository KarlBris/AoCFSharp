namespace AoC2026

open System
open AoC.Utils

module Day08 =

    let parseInput (input: string) : (char array) * int * int =
        let split = input |> lines

        let seed = split[0] |> words |> (fun a -> a[1]) |> Array.ofSeq
        let startIndex = split[1] |> words |> (fun a -> a[2]) |> int
        let length = split[2] |> words |> (fun a -> a[2]) |> int

        (seed, startIndex, length)

    let execute (step: int) (seed: char array) : char array =
        let copiedAndReversed = seed[(step - 1) .. ((step - 1) * 2)] |> Array.rev
        Array.append seed copiedAndReversed

    let rec generatePassword (step: int) (seed: char array) (passwordStart: int) (passwordLength: int) : string =
        if seed.Length > passwordStart + passwordLength then
            seed[(passwordStart - 1) .. (passwordStart - 2 + passwordLength)]
            |> String.Concat
        else
            let newArray = execute step seed
            generatePassword (step + 1) newArray passwordStart passwordLength

    let part1 (input: string) : string =
        let (seed, startIndex, length) = parseInput input
        generatePassword 1 seed startIndex length

    let part2 (input: string) : string = input
