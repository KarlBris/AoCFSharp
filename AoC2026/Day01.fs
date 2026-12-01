namespace AoC2026

open AoC.Utils

module Day01 =

    let parseInput (input: string) : int array = input |> lines |> Array.map int

    let makeFrequencyMap (input: string) : (int * int) array =
        input
        |> parseInput
        |> Array.fold (fun m i -> Map.change i (fun io -> Some((Option.defaultValue 1 io) + 1)) m) Map.empty
        |> Map.toArray

    let part1 (input: string) : string =
        input
        |> makeFrequencyMap
        |> Array.sortByDescending snd
        |> Array.take 3
        |> Array.map fst
        |> Array.fold (*) 1
        |> string

    let part2 (input: string) : string =
        input
        |> makeFrequencyMap
        |> Array.sortBy snd
        |> Array.take 3
        |> Array.map fst
        |> Array.fold (*) 1
        |> string
