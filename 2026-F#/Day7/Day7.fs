module Day7

open Util

type LocationType =
    | Location of int * int
    | Between of string * string
    | Offset of string * (int * int)

let parseLine (line: string) =
    match line with
        | t when t.Contains " is at " ->
            let parts = t.Split " is at "
            let coords = parts[1].Split ","
            (parts[0], Location (int coords[0], int coords[1]))
        | t when t.Contains " is between " ->
            let parts = t.Split " is between "
            let nodes = parts[1].Split " and "
            (parts[0], Between (nodes[0], nodes[1]))
        | t when t.Contains " from " ->
            let parts = t.Split " is "
            let info = parts[1].Split " from "
            let coords = info[0].Split ","
            (parts[0], Offset (info[1], (int coords[0], int coords[1])))
        | _ -> failwith "Error parsing"

let parseInput input = getTrimmedLines input |> Array.map parseLine |> Map.ofArray

let rec findCoordOfNode node (nodeMap: Map<string, LocationType>) =
    match nodeMap.TryFind node with
    | Some x ->
        match x with
        | Location (x, y) -> (x, y)
        | Between (n1, n2) ->
            let n1x, n1y = findCoordOfNode n1 nodeMap
            let n2x, n2y = findCoordOfNode n2 nodeMap
            ((n1x + n2x) / 2, (n1y + n2y) / 2)
        | Offset (n, (dx, dy)) ->
            let x, y = findCoordOfNode n nodeMap
            (x + dx, y + dy)
    | None -> failwithf "Node not found: %s" node

let runPart input node = parseInput input |> findCoordOfNode node |> fun (x, y) -> $"{x},{y}"
let part1 (input: string) = runPart input "SHOVEL"
let part2 (input: string) = runPart input "KPHPQC"

let part1TestExpected = "10185,13797"
let part2TestExpected = 0
