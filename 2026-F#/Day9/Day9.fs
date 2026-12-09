module Day9

open Util

type ConnectionType =
    | B //Blocked
    | O //Open
    | C //Connected

let Costs = Map [
    '.', 0L
    '#', 0L
    '|', 2L
    '-', 3L
    'F', 5L
    '7', 7L
    'L', 11L
    'J', 13L
]

let getCellNeighbours (grid: char[,]) y x =
    seq {(y - 1, x); (y, x + 1); (y + 1, x); (y, x - 1)}
    |> Seq.map (fun (yy, xx) ->
        if xx < 0 || yy < 0 || xx >= Array2D.length2 grid || yy >= Array2D.length1 grid then '#' else grid[yy,xx])
    |> fun s -> match Seq.toList s with
                | [ a; b; c; d ] -> (a, b, c, d)
                | _ -> failwith "Should only be 4 neighbours!"

let replaceCellIfPossible (grid: char[,]) y x =
    let top, right, bottom, left = getCellNeighbours grid y x

    let topCS = match top with
                | '#' | '-' | 'L' | 'J' -> B
                | '.' -> O
                | '|' | 'F' | '7' -> C
                | _ -> failwith "Error"

    let rightCS = match right with
                  | '#' | '|' | 'L' | 'F' -> B
                  | '.' -> O
                  | '-' | 'J' | '7' -> C
                  | _ -> failwith "Error"

    let bottomCS = match bottom with
                   | '#' | '-' | 'F' | '7' -> B
                   | '.' -> O
                   | '|' | 'L' | 'J' -> C
                   | _ -> failwith "Error"

    let leftCS = match left with
                 | '#' | '|' | 'J' | '7' -> B
                 | '.' -> O
                 | '-' | 'L' | 'F' -> C
                 | _ -> failwith "Error"

    match (topCS, rightCS, bottomCS, leftCS) with
    | B, B, (C | O), (C | O) | (B | O), (B | O), C, C -> '7'
    | (C | O), B, B, (C | O) | C, (B | O), (B | O), C -> 'J'
    | (C | O), (C | O), B, B | C, C, (B | O), (B | O) -> 'L'
    | B, (C | O), (C | O), B | (B | O), C, C, (B | O) -> 'F'
    | (C | O), B, (C | O), B | C, (B | O), C, (B | O) -> '|'
    | B, (C | O), B, (C | O) | (B | O), C, (B | O), C -> '-'
    | _ -> grid[y,x]

let rec fillInBlanks (grid: char[,]) =
    [ 0 .. Array2D.length1 grid - 1 ]
    |> Seq.fold (fun (g: char[,], c) y ->
        [ 0 .. Array2D.length2 grid - 1 ]
        |> Seq.fold (fun (gg: char[,], cc) x ->
            let newCell = replaceCellIfPossible gg y x
            if gg[y,x] = '.' && newCell <> gg[y,x] then
                let copy = Array2D.copy gg
                copy[y,x] <- newCell
                (copy, true)
            else (gg, cc)
        ) (g, c)
    ) (grid, false)
    |> fun (g, c) -> if c then fillInBlanks g else g

let getPositionFactor y x = 1L + (int64 y) + (1000L * (int64 x))

let priceGrid (grid: char[,]) =
    [ 0 .. Array2D.length1 grid - 1 ]
    |> Seq.fold (fun c y ->
        [ 0 .. Array2D.length2 grid - 1 ]
        |> Seq.fold (fun cc x -> cc + Costs[grid[y,x]] * getPositionFactor y x) c
    ) 0L

let completeCircuit grid = grid

let printGrid grid =
    printfn ""
    [ 0 .. Array2D.length1 grid - 1 ]
    |> Seq.iter (fun y ->
        [ 0 .. Array2D.length2 grid - 1 ]
        |> Seq.fold (fun cc x -> cc + string grid[y,x]) ""
        |> printfn "%A"
    )
    printfn ""
let part1 (input: string) =
    getGrid input
    |> fun x ->
        printGrid x
        printGrid (fillInBlanks x)
        ""
//    |> fillInBlanks
//    |> priceGrid |> string

let part2 (input: string) = getGrid input |> fillInBlanks |> completeCircuit |> priceGrid |> string

let part1TestExpected = "290521"
let part2TestExpected = "2663193"
