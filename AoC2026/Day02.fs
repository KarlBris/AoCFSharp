namespace AoC2026

open FSharpPlus

module Day02 =

    // TODO: put into Utils
    let rec repeat items =
        seq {
            yield! items
            yield! repeat items
        }

    let originalWaypoints = repeat "roygbv" |> Seq.drop 1

    let parseInput (input: string) : char array = input.Trim() |> Array.ofSeq

    let step (acc: int) (wps: char seq) (nextWaypoint: char) : (char seq) * int =
        let index = Seq.findIndex (fun wp -> wp = nextWaypoint) wps
        (Seq.drop (index + 1) wps, acc + index + 1)

    let part1 (input: string) : string =
        input
        |> parseInput
        |> Array.fold (fun (wps: char seq, acc) nextWaypoint -> step acc wps nextWaypoint) (originalWaypoints, 0)
        |> snd
        |> string

    let findBestPath (waypoints: char seq) (possibilities: char array) : int * (char seq) * char =
        possibilities
        |> Array.map (fun c -> (step 0 waypoints c), c)
        |> Array.sortByDescending (fst >> snd)
        |> Array.head
        |> (fun ((restWaypoints, dist), chosenChar) -> dist, restWaypoints, chosenChar)

    let decrementCharCount (charToDecrement: char) (chars: (char * int) array) : (char * int) array =
        let targetIndex = chars |> Array.findIndex (fun (c, _) -> c = charToDecrement)
        let target = chars[targetIndex]

        if snd target = 1 then
            chars |> Array.removeAt targetIndex
        else
            chars |> Array.replace [| target |] [| (fst target, (snd target) - 1) |]


    let rec optimize (distance: int) (waypoints: char seq) (chars: (char * int) array) : string =
        if chars |> Array.isEmpty then
            string distance
        else
            let (additionalDistance, restWaypoints, usedChar) =
                chars |> Array.map fst |> findBestPath waypoints

            let restChars = chars |> decrementCharCount usedChar

            optimize (distance + additionalDistance) restWaypoints restChars

    let part2 (input: string) : string =
        input |> parseInput |> Array.countBy id |> optimize 0 originalWaypoints
