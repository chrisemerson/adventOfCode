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

let parseInput input = getTrimmedLines input |> Array.map parseLine |> Array.toList

let solveLinearSystem (targetNode: string) (nodeList: (string * LocationType) list) =
    let nodes =
        nodeList
        |> List.collect (fun (k, v) ->
            match v with
            | Location _ -> [k]
            | Between (n1, n2) -> [k; n1; n2]
            | Offset (n, _) -> [k; n])
        |> List.distinct
        |> Array.ofList

    let idxMap = nodes |> Array.mapi (fun i name -> name, i) |> Map.ofArray
    let nVars = nodes.Length

    let rows =
        nodeList
        |> List.map (fun (k, v) ->
            let row = Array.zeroCreate<float> (nVars + 2)
            let ik = idxMap[k]

            match v with
            | Location (x, y) ->
                row[ik] <- 1.0
                row[nVars] <- float x
                row[nVars + 1] <- float y
            | Between (n1, n2) ->
                row[ik] <- 2.0
                row[idxMap[n1]] <- -1.0
                row[idxMap[n2]] <- -1.0
            | Offset (n, (dx, dy)) ->
                row[ik] <- 1.0
                row[idxMap[n]] <- -1.0
                row[nVars] <- float dx
                row[nVars + 1] <- float dy

            row)
        |> Array.ofList

    let nRows = rows.Length
    let mutable pivotRow = 0

    for col = 0 to nVars - 1 do
        if pivotRow < nRows then
            let mutable best = pivotRow
            for r = pivotRow + 1 to nRows - 1 do
                if abs (rows[r][col]) > abs (rows[best][col]) then
                    best <- r

            if abs (rows[best][col]) > 1e-9 then
                let tmp = rows[pivotRow]
                rows[pivotRow] <- rows[best]
                rows[best] <- tmp

                let div = rows[pivotRow][col]
                for c = col to nVars + 1 do
                    rows[pivotRow][c] <- rows[pivotRow][c] / div

                for r = 0 to nRows - 1 do
                    if r <> pivotRow && abs (rows[r][col]) > 1e-9 then
                        let factor = rows[r][col]
                        for c = col to nVars + 1 do
                            rows[r][c] <- rows[r][c] - factor * rows[pivotRow][c]

                pivotRow <- pivotRow + 1

    let targetCol = idxMap[targetNode]
    rows
    |> Array.tryPick (fun r ->
        if abs (r[targetCol] - 1.0) < 1e-6 then
            let otherNonZero =
                [| 0 .. nVars - 1 |]
                |> Array.exists (fun c -> c <> targetCol && abs (r[c]) > 1e-6)
            if not otherNonZero then
                Some (int (round r[nVars]), int (round r[nVars + 1]))
            else
                None
        else
            None)

let runPart input node = parseInput input |> solveLinearSystem node |> function
                                                                                         | Some (x, y) -> $"{x}, {y}"
                                                                                         | None -> "Error"

let part1 (input: string) = runPart input "SHOVEL"
let part2 (input: string) = runPart input "X"

let part1TestExpected = "10185,13797"
let part2TestExpected = 0
