namespace AoC2026

open System
open AoC.Utils

module Day08 =

    let parseInput (input: string) : (string) * int64 * int64 =
        let split = input |> lines

        let seed = split[0] |> words |> (fun a -> a[1])
        let startIndex = split[1] |> words |> (fun a -> a[2]) |> int64
        let length = split[2] |> words |> (fun a -> a[2]) |> int64

        (seed, startIndex, length)

    let rec wrapIndex (seedLength: int64) (index: int64) : int64 =
        if index < seedLength then
            index
        else
            let x = index - seedLength
            let n = (Math.Sqrt((8.0 * (float x)) + 1.0) - 1.0) / 2.0
            let nFloor = Math.Floor n

            let answer =
                nFloor
                + Math.Floor(((nFloor - n) * nFloor) + nFloor)
                |> int64

            wrapIndex seedLength answer

    let generatePassword (seed: string) (passwordStart: int64) (passwordLength: int64) : string =
        [| 0L .. (passwordLength - 1L) |]
        |> Array.map (fun i -> i + passwordStart - 1L)
        |> Array.map (wrapIndex seed.Length)
        |> Array.map (fun n -> seed[(int n)])
        |> String.Concat

    let part1 (input: string) : string =
        let (seed, startIndex, length) = parseInput input
        generatePassword seed startIndex length

    let part2 (input: string) : string =
        let (seed, startIndex, length) = parseInput input
        generatePassword seed (startIndex + 100000000000000L) length
