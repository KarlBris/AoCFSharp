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

    // do only after mirroring
    let mergeTransitive (instruction: Instruction) (allInstructions: Instruction array) : Instruction array =
        match instruction with
        | Relative (a, o, b) ->
            allInstructions
            |> Array.choose (fun i ->
                match i with
                | Relative (x ,o2 , y) ->
                    if b = x then
                        Some (Relative (a, addPos o o2, y))
                    else
                        None
                | _ -> None)
        | _ -> [|instruction|]

    let mergeTransitives (allInstructions: Instruction array): Instruction array =
        allInstructions
        |> Array.collect (fun i -> mergeTransitive i allInstructions)
        |> Array.append allInstructions
    
    let mirrorRelatives (instructions: Instruction array) : Instruction array =
        instructions
        |> Array.collect (fun i ->
            match i with
            | Exact _ -> [| i |]
            | Relative(a, offset, b) -> [| i; Relative(b, subtractPos (0, 0) offset, a) |]
            | Between(a, b, c) -> [| i; (Extrapolated(c, b, a)); (Extrapolated(b, c, a)) |]
            | Extrapolated _ -> [|i|])
    
    let findTransitiveOffset (instruction: Instruction) (allInstructions: Instruction array) : Instruction array =
        
        match instruction with
        | Between (a, b, c) ->
            // if b and c both connect to places 2 and 3 in another Between, with the same offset, add an offset from a to the place 1 in that between
            
            let bConnectedOffsets =
                allInstructions
                |> Array.choose (fun i ->
                    match i with
                    | Relative (a', o, b') ->
                        if a' = b then Some (o, b') elif b' = b then Some (subtractPos (0,0) o, a') else None
                    | _ -> None)
                |> Array.distinct
            let cConnectedOffsets =
                allInstructions
                |> Array.choose (fun i ->
                    match i with
                    | Relative (a', o, b') ->
                        if a' = c then Some (o, b') elif b' = c then Some (subtractPos (0,0) o, a') else None
                    | _ -> None)
                |> Array.distinct
            
            if bConnectedOffsets.Length <> 0 && cConnectedOffsets.Length <> 0 then
                let (bOffset, bConnection) = bConnectedOffsets[0]
                let (cOffset, cConnection) = cConnectedOffsets[0]
                
                if cOffset = bOffset then
                    let maybeBetweener =
                        allInstructions
                        |> Array.tryFind (fun i ->
                            match i with
                            | Between (x, y, z) -> bConnection = y && cConnection = z
                            | _ -> false)
                    
                    match maybeBetweener with
                    | Some (Between (x,y,z)) -> [|Relative (a, bOffset, x)|]
                    | _ -> [||]
                else
                    [||]
            else 
                [||]
        | Extrapolated (a, b, c) ->
            // see if the between is enough first
            [||]
        | _ -> [||]


    let followAndAddTransitiveBetweenOffsets (instructions: Instruction array) : Instruction array =
        
        let newOffsets = instructions |> Array.collect (fun i -> findTransitiveOffset i instructions)
        
        
        
        
        [|instructions; newOffsets|] |> Array.concat
    
    let replaceName (replacementMap : Map<string, string>) (name: string) : string =
        match replacementMap |> Map.tryFind name with
        | None -> name
        | Some newName -> newName
    
    let replaceId (replacementMap : Map<string, string>) (instruction: Instruction) : Instruction =
        match instruction with
        | Exact (x, p) -> Exact (replaceName replacementMap x, p)
        | Relative (x,p,y) -> Relative (replaceName replacementMap x,p,replaceName replacementMap y)
        | Between (x,y,z) -> Between (replaceName replacementMap x,replaceName replacementMap y,replaceName replacementMap z)
        | Extrapolated (x,y,z) -> Extrapolated (replaceName replacementMap x,replaceName replacementMap y,replaceName replacementMap z)

    let collapseEquals (instructions: Instruction array) : Instruction array =
        let (betweeners, _) = instructions |> Array.partition _.IsBetween
        
        let triples = 
            betweeners |> Array.map (fun a ->
                                     match a with
                                     | Between hej -> hej
                                     | _ -> failwith "")
            |> Array.collect (fun (a,b,c) -> [|(a,b,c);(b,c,a);(c,a,b)|])
        
        let equalIds =
            triples |> Array.map (fun (a,_,_) -> a) |> Array.distinct |> Array.fold (fun acc this ->
                    let thing =
                        triples
                        |> Array.filter (fun (hej,_,_) -> hej = this )
                        |> Array.map (fun (x,y,z) -> [|y;z|] |> Array.sort |> twoArrayToTuple)
                    
                    let allConnecteds = thing |> Array.collect (fun (x,y) -> [|x;y|])
                    
                    let equalIds = allConnecteds |> Array.countBy id |> Array.filter (fun (_,n) -> n > 1) |> Array.map fst |> Array.map (fun found -> thing |> Array.choose (fun (foo, bar) ->
                        if foo = found then Some bar elif bar = found then Some foo else None))
                    
                    Array.append acc equalIds
                    
                    ) [||]
            
        let singleReplacements =
            equalIds
            |> Array.map (fun equalList ->
                let (h::t) = equalList |> List.ofArray
                t |> List.map (fun tailElement -> (h,tailElement)) |> Array.ofList
                )
            |> Array.concat
            |> Map.ofArray
         
         
        instructions
        |> Array.map (replaceId singleReplacements)

    let rec collapseSteadyState (instructions: Instruction array) : Instruction array =
        let newInstructions = instructions |> collapseEquals |> mirrorRelatives |> collapseEquals |> followAndAddTransitiveBetweenOffsets |> Array.distinct

        if newInstructions = instructions then
            printfn "..."
            instructions
        else
            printfn "!"
            collapseSteadyState newInstructions
    

    let rec placeInstructions (map: Map<string, Position>) (instructions: Instruction array) : (Map<string, Position> * Instruction array) =

        let (resultMap, resultRest) =
            instructions
            //|> collapseSteadyState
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
            (map, instructions)
        else
            placeInstructions resultMap (resultRest |> Array.ofList)
    
    let part1 (input: string) : string =
        let foo = input |> parseInput |> mirrorRelatives

        let huh = foo |> placeInstructions Map.empty |> fst

        huh["SHOVEL"] |> (fun (x, y) -> $"{x},{y}")

    let printMap ((maxX, maxY): Position) (map: Map<Position, char>) : string =
        [| 0..maxY |]
        |> Array.map (fun y ->
            [| 0..maxX |]
            |> Array.map (fun x -> map |> Map.tryFind (x, y) |> Option.defaultValue ' ')
            |> String
            |> (fun s -> $"%A{s}"))
        |> String.concat "\n"

    let instructionToString (instruction: Instruction) : string =
        match instruction with
        | Exact (x,(pX,pY)) -> $"{x} is at {pX},{pY}"
        | Relative (a,(pX,pY),b) -> $"{a} is {pX},{pY} from {b}"
        | Between (a,b,c) -> $"{a} is between {b} and {c}"
        | Extrapolated (a,b,c) -> $"{b} -> {c} is {c} to {a}"

    let printMapAutoBounds (map: Map<Position, char>) : string =
        let positions = map |> Map.toArray |> Array.map fst

        let max = (positions |> Array.maxBy fst |> fst, positions |> Array.maxBy snd |> snd)

        printMap max map
    
    let part2 (input: string) : string =
        let rawInstructions = input |> parseInput

        let completedInstructions = rawInstructions |> mirrorRelatives |> followAndAddTransitiveBetweenOffsets
        
        let collapsedBullshit = collapseEquals completedInstructions
        let collapsedAgain = collapseEquals collapsedBullshit
        
        let collapsedEqual = collapsedBullshit = collapsedAgain
        
        let collapsedSteady = collapseSteadyState rawInstructions

        let (huh, instructionsLeft) = collapsedSteady |> placeInstructions Map.empty

        let values = huh |> Map.values

        let minX = values |> Seq.minBy fst |> fst
        let minY = values |> Seq.minBy snd |> snd

        let fixedInstructions = rawInstructions |> collapseEquals |> Array.map instructionToString |> String.concat "\n"
        
        let instructionsLeftString = instructionsLeft |> Array.map instructionToString |> String.concat "\n"
        
        let extrapolatedInCompleted = completedInstructions |> Array.filter _.IsExtrapolated |> Array.length
        let extrapolatedInLeft = instructionsLeft |> Array.filter _.IsExtrapolated |> Array.length
        

        let resizeFactor = 5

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
