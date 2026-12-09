namespace AoC2026

open AoC.Utils
open FSharpPlus
open FSharpPlus.Control

module Day09 =

    type TraceMap = Map<Position, char array>

    type OpeningStatus =
        | Clear
        | Blocked
        | Connection

    let parseInput (input: string) : TraceMap =
        input
        |> lines
        |> Array.mapi (fun y line ->
            line
            |> Seq.mapi (fun x char -> ((x, y), [| char |]))
            |> Seq.toArray)
        |> Array.concat
        |> Map.ofArray

    let traceCost (((x, y), trace): Position * char array) : int64 =
        let basePrintTime =
            match trace with
            | [| trace |] ->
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

    let directions =
        Map.ofArray [| ('|', [| N; S |])
                       ('-', [| W; E |])
                       ('L', [| N; E |])
                       ('J', [| N; W |])
                       ('7', [| S; W |])
                       ('F', [| S; E |])
                       ('#', [||]) |]

    let openDirections (c: char) : Direction array = directions[c]

    let blockedDirections (c: char) : Direction array =
        [| N; S; E; W |]
        |> Array.filter (fun dir -> not (Array.contains dir (openDirections c)))

    let getOpeningStatusForDirection (map: TraceMap) ((pos, dir): (Position * Direction)) : OpeningStatus * Direction =
        let status =
            match map |> Map.tryFind pos with
            | None -> Blocked
            | Some [| value |] ->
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
            | Some arr -> Clear // multiple candidates means still open

        (status, directionReverse dir)

    let connectionBlocks = [| '|'; '-'; 'F'; '7'; 'L'; 'J' |]

    let deduceTrace (neighborStatuses: (OpeningStatus * Direction) array) : char option =
        let blocked =
            neighborStatuses
            |> Array.choose (fun (s, d) -> if s = Blocked then Some d else None)
            |> Array.sort

        let connected =
            neighborStatuses
            |> Array.choose (fun (s, d) -> if s = Connection then Some d else None)
            |> Array.sort

        let maybeSameBlocked =
            connectionBlocks
            |> Array.map (fun c -> (c, (blockedDirections c) |> Array.sort))
            |> Array.tryFind (fun (_, dirArray) -> dirArray = blocked)

        match maybeSameBlocked with
        | Some (c, _) -> Some c
        | None ->
            let maybeSameConnected =
                connectionBlocks
                |> Array.map (fun c -> (c, (openDirections c) |> Array.sort))
                |> Array.tryFind (fun (_, dirArray) -> dirArray = connected)

            match maybeSameConnected with
            | None -> None
            | Some (c, _) -> Some c

    let neighbors (pos: Position) : (Position * Direction) array =
        manhattanNeighborPositions
        |> Array.map (fun (p, d) -> (addPos p pos, directionReverse d))

    let tryDeduceTraceForPosition (map: TraceMap) (pos: Position) : char option =
        pos
        |> neighbors
        |> Array.map (getOpeningStatusForDirection map)
        |> deduceTrace

    let rec steadyStateDeductions (map: TraceMap) : TraceMap =
        let valuesToAdd =
            map
            |> Map.filter (fun _ v -> v = [| '.' |])
            |> Map.keys
            |> Seq.choose (fun pos ->
                tryDeduceTraceForPosition map pos
                |> Option.map (fun v -> (pos, [| v |])))

        let newMap = Map.addMany valuesToAdd map

        if newMap = map then
            map
        else
            steadyStateDeductions newMap

    let printArrayMap (map: TraceMap) : unit =
        printfn "-----------------"
        map
        |> Map.map (fun _ v ->
            v
            |> Array.tryExactlyOne
            |> Option.defaultValue '.')
        |> printMapAutoBounds

    let part1 (input: string) : string =
        input
        |> parseInput
        |> steadyStateDeductions
        |> Map.toArray
        |> Array.map traceCost
        |> Array.sum
        |> string

    let isValidCharacter (map: TraceMap) (pos: Position) (c: char) : bool =
        let directionsInWhichItIsOpen =
            pos
            |> neighbors
            |> Array.map (getOpeningStatusForDirection map)
            |> Array.filter (fun (s, _) -> s = Clear || s = Connection)
            |> Array.map snd

        // c pekar mot koppling eller tomrum
        let isConnectingToOpenOrConnection =
            c
            |> openDirections
            |> Array.forall (fun d -> Array.contains d directionsInWhichItIsOpen)

        // L. -> LF ska inte vara tillåtet. dvs, inga inkommande får blockeras
        let directionsFromWhichConnectionsAreWaiting =
            pos
            |> neighbors
            |> Array.map (getOpeningStatusForDirection map)
            |> Array.filter (fun (s, _) -> s = Connection)
            |> Array.map snd

        // c ryggar inte mot koppling
        let isNotBlockingIncomingConnections =
            c
            |> blockedDirections
            |> Array.exists (fun d -> Array.contains d directionsFromWhichConnectionsAreWaiting)
            |> not

        isConnectingToOpenOrConnection
        && isNotBlockingIncomingConnections

    let candidates (map: TraceMap) (pos: Position) : char array =
        connectionBlocks
        |> Array.filter (isValidCharacter map pos)

    let extendPosOutward ((pX, pY): Position) (steps: int) : Position array =
        [| for x in pX - steps .. pX + steps do
               for y in pY - steps .. pY + steps do
                   yield (x, y) |]

    let rec reduceCandidates (map: TraceMap) (pos: Position) (size: int) : TraceMap =
        let updatedPositions = extendPosOutward pos size

        let updatedStuff =
            updatedPositions
            |> Array.map (fun p ->
                match map |> Map.tryFind p with
                | None -> None
                | Some value -> Some (p, value |> Array.filter (isValidCharacter map p)))
            |> Array.choose id

        let newMap = map |> Map.addMany updatedStuff

        if newMap = map then
            map
        else
            reduceCandidates newMap pos (size + 1)

    let isCandidateLegal (map: TraceMap) : bool =
        // detect candidate solution with empty positions, too small closed loops, or multiple closed loops



        let hasEmptyCandidates = map |> Map.values |> Seq.exists Array.isEmpty

        not hasEmptyCandidates

    [<TailCall>]
    let rec selectCandidate (map: TraceMap) : TraceMap array =
        if map
           |> Map.values
           |> Seq.forall (fun v -> v.Length = 1) then
            [| map |]
        else

            printfn "--- new candidate selection ---"
            // printArrayMap map

            let candidatesLeft = 
                map
                |> Map.filter (fun _ v -> v.Length > 1)
                |> Map.keys
            
            printfn $"{candidatesLeft |> Seq.length} candidate positions left"
            
            let selectedPos =
                candidatesLeft
                |> Seq.head
                
            printfn "a"

            let candidateMaps =
                map[selectedPos]
                |> Array.map (fun c -> map |> Map.add selectedPos [| c |]) // create maps with the candidate positions filled in

            printfn "b"

            let reducedCandidates =
                candidateMaps
                |> Array.map (fun m -> reduceCandidates m selectedPos 1) // recursively remove invalid candidates from the map

            printfn "c"
            let legalCandidates = reducedCandidates |> Array.filter isCandidateLegal // remove candidate solution with empty positions, too small closed loops, or multiple closed loops

            printfn "d"
            // foreach in legalCandidates, recursively call selectCandidate
            legalCandidates |> Array.collect selectCandidate


    let part2 (input: string) : string =
        // place candidates for legal traces in all open positions of the naively deduced map
        // it's probably not possible to resolve any immediately, so don't even try it
        // take a candidate position (first by position sorting or whatever), and for each of its candidates do:
        //     steadyState eliminate any that are blocked from connecting (open<->connection is still allowed)
        //     if any positions have no valid candidates at all as a result from this, discard the current candidate
        //     find the closed loops. if there are either more than one, or if there exists connectors that are not part of the loop, discard the current candidate
        //     if any unresolved candidates still exist, recursively call with the next candidate (first by position sorting or whatever)
        // when done, there should be one or more candidate solutions. The remaining solution should consist of a single closed loop
        // then calculate total trace cost

        // alternative approach if this is too slow: do the above thing for every cluster of unknowns, each returning
        // a list of possible solutions. then, permute the solutions and find the one that makes a complete loop

        let naivelyDeducedMap = input |> parseInput |> steadyStateDeductions

        let candidatesMap =
            naivelyDeducedMap
            |> Map.filter (fun _ v -> v = [| '.' |])
            |> Map.keys
            |> Seq.map (fun pos -> (pos, candidates naivelyDeducedMap pos))

        let combinedMap = naivelyDeducedMap |> Map.addMany candidatesMap

        let foo = selectCandidate combinedMap

        foo |> Array.iter printArrayMap
        
        // printArrayMap combinedMap
        ""
