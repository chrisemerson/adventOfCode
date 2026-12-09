module Day9

open Util

type ConnectionType = B | O | C //Blocked, Open, Connected
type Dir = U | D | L | R
type CheckStatus = Solved of int | Incomplete of int * int | Wrong
let Costs = Map [ '.', 0L; '#', 0L; '|', 2L; '-', 3L; 'F', 5L; '7', 7L; 'L', 11L; 'J', 13L ]

let getCellNeighbours (grid: char[,]) y x =
    seq {(y - 1, x); (y, x + 1); (y + 1, x); (y, x - 1)}
    |> Seq.map (fun (yy, xx) ->
        if xx < 0 || yy < 0 || xx >= Array2D.length2 grid || yy >= Array2D.length1 grid then '#' else grid[yy,xx])
    |> fun s -> match Seq.toList s with
                | [ a; b; c; d ] -> (a, b, c, d)
                | _ -> failwith "Should only be 4 neighbours!"

let getCellNeighboursConnectionStatuses (grid: char[,]) y x =
    let top, right, bottom, left = getCellNeighbours grid y x
    let err = "Error parsing connection statuses of neighbours"

    let topCS = match top with | '#' | '-' | 'L' | 'J' -> B | '.' -> O | '|' | 'F' | '7' -> C | _ -> failwith err
    let rightCS = match right with | '#' | '|' | 'L' | 'F' -> B | '.' -> O | '-' | 'J' | '7' -> C | _ -> failwith err
    let bottomCS = match bottom with | '#' | '-' | 'F' | '7' -> B | '.' -> O | '|' | 'L' | 'J' -> C | _ -> failwith err
    let leftCS = match left with | '#' | '|' | 'J' | '7' -> B | '.' -> O | '-' | 'L' | 'F' -> C | _ -> failwith err

    (topCS, rightCS, bottomCS, leftCS)

let replaceCellIfPossible (grid: char[,]) y x =
    match getCellNeighboursConnectionStatuses grid y x with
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

let findPossibilitiesOfDamagedCell (grid: char[,]) y x =
    let topCS, rightCS, bottomCS, leftCS = getCellNeighboursConnectionStatuses grid y x

    [ (topCS, "7F-", "LJ|"); (rightCS, "7J|", "LF-"); (bottomCS, "JL-", "F7|"); (leftCS, "LF|", "7J-") ]
    |> List.fold (fun (acc: char list) (cs, blockedChars, connectedChars) ->
           match cs with
           | B -> acc |> List.filter blockedChars.Contains
           | C -> acc |> List.filter connectedChars.Contains
           | _ -> acc
       ) ['F'; 'L'; '7'; 'J'; '|'; '-']

let findPossibilitiesOfDamagedCells (grid: char[,]) =
    Array2D.mapi (fun y x cell -> if cell = '.' then findPossibilitiesOfDamagedCell grid y x else [ cell ]) grid

let checkGrid (grid: char[,]) =
    let rec step y x l d =
        if l > 0 && x = 0 && y = 0 then Solved l
        else match grid[y,x], d with
             | 'F', U -> step y (x + 1) (l + 1) R | 'F', L -> step (y + 1) x (l + 1) D
             | 'J', D -> step y (x - 1) (l + 1) L | 'J', R -> step (y - 1) x (l + 1) U
             | 'L', D -> step y (x + 1) (l + 1) R | 'L', L -> step (y - 1) x (l + 1) U
             | '7', U -> step y (x - 1) (l + 1) L | '7', R -> step (y + 1) x (l + 1) D
             | '|', U -> step (y - 1) x (l + 1) U | '|', D -> step (y + 1) x (l + 1) D
             | '-', L -> step y (x - 1) (l + 1) L | '-', R -> step y (x + 1) (l + 1) R
             | '.', _ -> Incomplete (y, x)
             | '#', _ -> Wrong
             | _ -> failwith "Something went wrong"

    let hashCount = [ 0 .. Array2D.length1 grid - 1 ]
                    |> Seq.fold (fun c y ->
                        [ 0 .. Array2D.length2 grid - 1 ]
                        |> Seq.fold (fun cc x -> cc + (if grid[y,x] = '#' then 1 else 0)) c
                    ) 0

    let loopLen = step 0 0 0 U

    match loopLen with
    | Incomplete (y, x) -> Incomplete (y, x)
    | Solved l when l = (Array2D.length1 grid) * (Array2D.length2 grid) - hashCount -> Solved l
    | _ -> Wrong

let rec completeCircuit grid =
    match checkGrid grid with
    | Solved _ -> Some grid
    | Wrong -> None
    | Incomplete (y, x) ->
        let possibilities = findPossibilitiesOfDamagedCells grid
        let subs = [ 0 .. Array2D.length1 grid - 1 ]
                   |> Seq.fold (fun acc y ->
                       [ 0 .. Array2D.length2 grid - 1 ]
                       |> Seq.fold (fun acci x -> if grid[y,x] = '.' then (y, x, possibilities[y,x]) :: acci else acci) acc
                   ) []

        if subs.Length = 0  || subs |> List.exists (fun (_, _, ps) -> ps.IsEmpty) then None
        else
            subs
            |> List.find (fun (sy, sx, ps) -> sy = y && sx = x)
            |> (fun (y, x, ps) ->
                    ps
                    |> List.tryPick (fun char ->
                    let copy = Array2D.copy grid
                    copy[y,x] <- char
                    completeCircuit (fillInBlanks copy)))

let part1 (input: string) = getGrid input |> fillInBlanks |> priceGrid |> string
let part2 (input: string) = getGrid input |> fillInBlanks |> completeCircuit |> Option.get |> priceGrid |> string

let part1TestExpected = "290521"
let part2TestExpected = "662985"
