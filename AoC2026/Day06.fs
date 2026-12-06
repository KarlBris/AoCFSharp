namespace AoC2026

open System
open AoC.Utils

module Day06 =

    type Connection = int * (int array)
    type WeakConnection = (int * int)

    let parseInput (input: string) : Connection array =
        input
        |> lines
        |> Array.map (fun l ->
            let (f, ts) = l |> hyphens |> twoArrayToTuple
            let f' = int f
            let ts' = ts |> commas |> Array.map int
            (f', ts'))

    let normalizeConnection ((f, ts): Connection) : WeakConnection array =
        ts |> Array.map (fun t -> ((min f t), (max f t)))

    let findCorner (connections: WeakConnection array) : int =
        connections |> Array.countBy fst |> Array.find (fun e -> snd e = 2) |> fst

    let findOpenPositions (mapSize: int) (map: Map<Position, int>) : (Position * (int array)) array =
        let keys = map |> Map.keys

        let allPositions =
            [| for x in 0 .. (mapSize - 1) do
                   for y in 0 .. (mapSize - 1) -> x, y |]

        allPositions
        |> Array.filter (fun pos -> (not (Seq.contains pos keys)))
        |> Array.map (fun pos -> (pos, manhattanNeighborPositions |> Array.map (fun (mp, _) -> addPos pos mp)))
        |> Array.map (fun (thisPos, neighborPositions) ->
            (thisPos, neighborPositions |> Array.filter (fun p -> keys |> Seq.contains p)))
        |> Array.filter (fun (_, nps) -> nps.Length <> 0)
        |> Array.map (fun (tp, nps) -> (tp, nps |> Array.map (fun np -> map[np])))

    let findConnection (connections: WeakConnection array) (neighbors: int array) : int * (WeakConnection array) =
        let connectingId =
            connections
            |> Array.groupBy fst
            |> Array.map (fun (a, b) -> (a, b |> Array.map snd))
            |> Array.find (fun (_, connections) -> neighbors |> Array.forall (fun n -> Array.contains n connections))
            |> fst

        let trimmedConnections =
            connections |> Array.filter (fun (f, _) -> f <> connectingId)

        (connectingId, trimmedConnections)

    let rec fillPositions
        (map: Map<Position, int>)
        (connections: WeakConnection array)
        (openPositions: (Position * (int array)) list)
        : Map<Position, int> * (WeakConnection array) =
        match openPositions with
        | [] -> (map, connections)
        | ((pos, neighbors) :: ops) ->
            let (connectingId, trimmedConnections) = findConnection connections neighbors

            let updatedMap = map |> Map.add pos connectingId

            fillPositions updatedMap trimmedConnections ops

    let rec fillMap
        (edgeLength: int)
        (map: Map<Position, int>)
        (connections: WeakConnection array)
        : Map<Position, int> =
        match findOpenPositions edgeLength map with
        | [||] -> map
        | openPositions ->
            let (updatedMap, trimmedConnections) =
                openPositions
                |> Array.sortByDescending (fun (_, ns) -> ns.Length)
                |> List.ofArray
                |> fillPositions map connections

            fillMap edgeLength updatedMap trimmedConnections

    let makeMap (input: string) : Map<Position, int> =
        let weakConnections =
            input
            |> parseInput
            |> Array.collect normalizeConnection
            |> Array.collect (fun (a, b) -> [| (a, b); (b, a) |])
            |> Array.sort

        let corner = findCorner weakConnections

        let uniqueIds =
            weakConnections
            |> Array.collect (fun (f, t) -> [| f; t |])
            |> Set.ofArray
            |> Set.toArray

        let squareEdgeLength = Math.Sqrt(uniqueIds.Length) |> int

        let startMap: Map<Position, int> = [ (0, 0), corner ] |> Map.ofList

        fillMap squareEdgeLength startMap (weakConnections |> Array.filter (fun (f, _) -> f <> corner))

    let part1 (input: string) : string =
        let map = makeMap input

        let maxXPos = map |> Map.keys |> Seq.maxBy fst |> fst

        let halfPos = maxXPos / 2

        map[(halfPos, halfPos)] |> string

    let rec rotateMap (times: int) (invertedMap: Map<int, Position>) : Map<int, Position> =
        if times = 0 then
            invertedMap
        else
            invertedMap |> Map.map (fun _ (x, y) -> (-y, x)) |> rotateMap (times - 1)

    let mirrorMap (invertedMap: Map<int, Position>) : Map<int, Position> =
        invertedMap |> Map.map (fun _ (x, y) -> (-x, y))

    let translateMap (translation: Position) (invertedMap: Map<int, Position>) : Map<int, Position> =
        invertedMap |> Map.map (fun _ p -> addPos p translation)

    let satisfiesOrientation (map: Map<int, Position>) : bool =
        let (x1, y1) = map[1]
        let (x2, y2) = map[2]
        let (x3, y3) = map[3]

        let condition1 = y1 < y2 && y3 < y2
        let condition2 = x1 < x3 && x2 < x3

        condition1 && condition2

    let part2 (input: string) : string =
        let invertedMap =
            makeMap input |> Map.toArray |> Array.map (fun (a, b) -> (b, a)) |> Map.ofArray

        let isRealInput = invertedMap |> Map.keys |> Seq.length > 10
        let targetLight = if isRealInput then 2026 else 7
        let idOnePosition = if isRealInput then (47, 30) else (11, 20)

        let correctlyOrientedMap =
            [| invertedMap; (mirrorMap invertedMap) |]
            |> Array.collect (fun map -> [| 0..3 |] |> Array.map (fun rotationTimes -> rotateMap rotationTimes map))
            |> Array.find satisfiesOrientation

        let positionOffset = subtractPos idOnePosition correctlyOrientedMap[1]
        let translatedMap = translateMap positionOffset correctlyOrientedMap

        translatedMap[targetLight] |> (fun (x, y) -> $"{x},{y}")
