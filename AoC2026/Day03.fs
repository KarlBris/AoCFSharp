namespace AoC2026

open AoC.Utils
open FSharpPlus

module Day03 =

    type Square = Position * Position * Position * Position

    // TODO: Put into Utils
    let parseInput (input: string) : Map<Position, unit> =
        input
        |> lines
        |> Array.mapi (fun y line ->
            line
            |> Array.ofSeq
            |> Array.mapi (fun x c -> if c = '#' then Some(x, y) else None)
            |> Array.choose id)
        |> Array.concat
        |> Array.map (fun p -> (p, ()))
        |> Map.ofArray

    let candidates (p: Position) (ps: Position list) : Position list =
        ps |> List.filter (fun (_, y) -> (snd p) = y)

    let candidatesRotated ((px, py): Position) (ps: Position list) : Position list =
        ps |> List.filter (fun (x, y) -> x > px && y >= py)

    let tryMakeSquare (allPositions: Map<Position, unit>) ((topLeft, topRight): Position * Position) : Square option =
        let tLx, tLy = topLeft
        let tRx, tRy = topRight
        let xDistance = tRx - tLx
        let yDistance = tRy - tLy
        let bottomLeft = (tLx - yDistance, tLy + xDistance)
        let bottomRight = (tRx - yDistance, tRy + xDistance)
        let bottomLeftValue = Map.tryFind bottomLeft allPositions
        let bottomRightValue = Map.tryFind bottomRight allPositions

        match (bottomLeftValue, bottomRightValue) with
        | Some _, Some _ -> Some(topLeft, topRight, bottomLeft, bottomRight)
        | _ -> None

    let tryMakeSquares (p: Position) (allPositions: Map<Position, unit>) (candidates: Position list) : Square list =
        candidates
        |> List.map (fun candidate -> (p, candidate))
        |> List.map (tryMakeSquare allPositions)
        |> List.choose id

    let rec checkPositions
        (rotated: bool)
        (acc: Square list)
        (positions: Position list)
        (allPositions: Map<Position, unit>)
        =
        match positions with
        | [] -> acc
        | p :: ps ->
            let newSquares =
                if rotated then
                    candidatesRotated p ps
                else
                    candidates p ps
                |> tryMakeSquares p allPositions

            checkPositions rotated (List.concat [ acc; newSquares ]) ps allPositions

    let run (rotated: bool) (input: string) : string =
        let positions = input |> parseInput
        let positionList = positions |> Map.keys |> Seq.toList

        checkPositions rotated [] positionList positions |> List.length |> string

    let part1 (input: string) : string = run false input

    let part2 (input: string) : string = run true input
