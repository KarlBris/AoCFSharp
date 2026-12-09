namespace AoC2026

open AoC.Utils
open FSharpPlus

module Day09 =

    type TraceMap = Map<Position, char>

    type OpeningStatus =
        | Clear
        | Blocked
        | Connection

    let parseInput (input: string) : TraceMap =
        input
        |> lines
        |> Array.mapi (fun y line -> line |> Seq.mapi (fun x char -> ((x, y), char)) |> Seq.toArray)
        |> Array.concat
        |> Map.ofArray

    let traceCost (((x, y), trace): Position * char) : int64 =
        let basePrintTime =
            match trace with
            | '|' -> 2L
            | '-' -> 3L
            | 'F' -> 5L
            | '7' -> 7L
            | 'L' -> 11L
            | 'J' -> 13L
            | _ -> 0L

        let positionFactor = (1L + (int64 y) + ((int64 x) * 1000L))

        basePrintTime * positionFactor

    let openDirections (c: char) : Direction array =
        match c with
        | '|' -> [| N; S |]
        | '-' -> [| W; E |]
        | 'L' -> [| N; E |]
        | 'J' -> [| N; W |]
        | '7' -> [| S; W |]
        | 'F' -> [| S; E |]
        | _ -> failwith "the elves fucked up again"

    let blockedDirections (c: char) : Direction array =
        [| N; S; E; W |]
        |> Array.filter (fun dir -> not (Array.contains dir (openDirections c)))

    let getOpeningStatusForDirection (map: TraceMap) ((pos, dir): (Position * Direction)) : OpeningStatus * Direction =
        let status =
            match map |> Map.tryFind pos with
            | None -> Blocked
            | Some value ->
                match value with
                | '|'
                | '-'
                | 'F'
                | '7'
                | 'L'
                | 'J' ->
                    if openDirections value |> Array.contains dir then
                        Connection
                    else
                        Blocked
                | '.' -> Clear
                | '#' -> Blocked
                | c -> failwith $"the elves messed up somehow. '{c}' should not exist"

        (status, directionReverse dir)

    let deduceTrace (neighborStatuses: (OpeningStatus * Direction) array) : char option =
        let blocked =
            neighborStatuses
            |> Array.choose (fun (s, d) -> if s = Blocked then Some d else None)
            |> Array.sort

        let connected =
            neighborStatuses
            |> Array.choose (fun (s, d) -> if s = Connection then Some d else None)
            |> Array.sort

        let connectionBlocks = [| '|'; '-'; 'F'; '7'; 'L'; 'J' |]

        let maybeSameBlocked =
            connectionBlocks
            |> Array.map (fun c -> (c, (blockedDirections c) |> Array.sort))
            |> Array.tryFind (fun (_, dirArray) -> dirArray = blocked)

        match maybeSameBlocked with
        | Some(c, _) -> Some c
        | None ->
            let maybeSameConnected =
                connectionBlocks
                |> Array.map (fun c -> (c, (openDirections c) |> Array.sort))
                |> Array.tryFind (fun (_, dirArray) -> dirArray = connected)

            match maybeSameConnected with
            | None -> None
            | Some(c, _) -> Some c

    let tryDeduceTraceForPosition (map: TraceMap) (pos: Position) : char option =
        manhattanNeighborPositions
        |> Array.map (fun (p, d) -> (addPos p pos, directionReverse d))
        |> Array.map (getOpeningStatusForDirection map)
        |> deduceTrace

    let rec steadyStateDeductions (map: TraceMap) : TraceMap =
        let valuesToAdd =
            map
            |> Map.filter (fun _ v -> v = '.')
            |> Map.keys
            |> Seq.choose (fun pos -> tryDeduceTraceForPosition map pos |> Option.map (fun v -> (pos, v)))

        let newMap = Map.addMany valuesToAdd map

        if newMap = map then map else steadyStateDeductions newMap

    let part1 (input: string) : string =
        input
        |> parseInput
        |> steadyStateDeductions
        |> Map.toArray
        |> Array.map traceCost
        |> Array.sum
        |> string

    let part2 (input: string) : string =
        let naivelyDeducedMap = input |> parseInput |> steadyStateDeductions

        // place candidates for legal traces in all open positions of the naively deduced map
        // it's probably not possible to resolve any immediately, so don't even try it
        // take a candidate position (first by position sorting or whatever), and for each of its candidates do:
        //     steadyState eliminate any that are blocked from connecting (open<->connection is still allowed)
        //     if any positions have no valid candidates at all as a result from this, discard the current candidate
        //     if any unresolved candidates still exist, recursively call with the next candidate (first by position sorting or whatever)
        // when done, there should be one or more candidate solutions. Find the solution that consists of a single loop
        // then calculate total trace cost

        input
