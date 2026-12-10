module Day9

open Util

type ConnectionType = B | O | C //Blocked, Open, Connected
type Dir = U | D | L | R
type CheckStatus = Solved of int | Incomplete of int * int | Wrong

type TeamTracker (totalTiles: int) =
    let leader = Array.init totalTiles id
    let teamSize = Array.create totalTiles 1

    member _.Find(tile: int) =
        let mutable current = tile
        while current <> leader[current] do
            leader[current] <- leader[leader[current]]
            current <- leader[current]
        current

    member this.Union(tileA: int, tileB: int) =
        let teamA = this.Find(tileA)
        let teamB = this.Find(tileB)
        if teamA <> teamB then
            if teamSize[teamA] < teamSize[teamB] then
                leader[teamA] <- teamB
                teamSize[teamB] <- teamSize[teamB] + teamSize[teamA]
            else
                leader[teamB] <- teamA
                teamSize[teamA] <- teamSize[teamA] + teamSize[teamB]

    member this.Size(tile: int) = teamSize[this.Find(tile)]

let buildTeams (grid: char[,]) =
    let rows, cols = Array2D.length1 grid, Array2D.length2 grid
    let teams = TeamTracker(rows * cols)
    let id y x = y * cols + x

    for y in 0 .. rows - 1 do
        for x in 0 .. cols - 1 do
            let u = id y x
            match grid[y,x] with
            | 'F' ->
                if x + 1 < cols then teams.Union(u, id y (x + 1))
                if y + 1 < rows then teams.Union(u, id (y + 1) x)
            | '7' ->
                if x - 1 >= 0 then teams.Union(u, id y (x - 1))
                if y + 1 < rows then teams.Union(u, id (y + 1) x)
            | 'L' ->
                if x + 1 < cols then teams.Union(u, id y (x + 1))
                if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
            | 'J' ->
                if x - 1 >= 0 then teams.Union(u, id y (x - 1))
                if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
            | '|' ->
                if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
                if y + 1 < rows then teams.Union(u, id (y + 1) x)
            | '-' ->
                if x - 1 >= 0 then teams.Union(u, id y (x - 1))
                if x + 1 < cols then teams.Union(u, id y (x + 1))
            | _ -> ()

    teams

let Costs = Map [ '.', 0L; '#', 0L; '|', 2L; '-', 3L; 'F', 5L; '7', 7L; 'L', 11L; 'J', 13L ]

let getCellNeighbours (grid: char[,]) y x =
    seq {(y - 1, x); (y, x + 1); (y + 1, x); (y, x - 1)}
    |> Seq.map (fun (yy, xx) ->
        if xx < 0 || yy < 0 || xx >= Array2D.length2 grid || yy >= Array2D.length1 grid then '#' else grid[yy,xx])
    |> fun s -> match Seq.toList s with
                | [ a; b; c; d ] -> (a, b, c, d)
                | _ -> failwith "Should only be 4 neighbours!"

let getCellNeighboursConnectionStatuses (teams: TeamTracker) (targetLen: int) (grid: char[,]) y x =
    let top, right, bottom, left = getCellNeighbours grid y x
    let cols = Array2D.length2 grid
    let u = y * cols + x
    let err = "Error parsing connection statuses of neighbours"

    //Returns B (Blocked) if connecting to (ny, nx) would close a loop before visiting the whole board
    let openOrLoopBlocked ny nx =
        let v = ny * cols + nx
        if teams.Find(u) = teams.Find(v) && teams.Size(u) < targetLen then B else O

    let topCS = match top with | '#' | '-' | 'L' | 'J' -> B | '.' -> openOrLoopBlocked (y - 1) x | '|' | 'F' | '7' -> C | _ -> failwith err
    let rightCS = match right with | '#' | '|' | 'L' | 'F' -> B | '.' -> openOrLoopBlocked y (x + 1) | '-' | 'J' | '7' -> C | _ -> failwith err
    let bottomCS = match bottom with | '#' | '-' | 'F' | '7' -> B | '.' -> openOrLoopBlocked (y + 1) x | '|' | 'L' | 'J' -> C | _ -> failwith err
    let leftCS = match left with | '#' | '|' | 'J' | '7' -> B | '.' -> openOrLoopBlocked y (x - 1) | '-' | 'L' | 'F' -> C | _ -> failwith err

    (topCS, rightCS, bottomCS, leftCS)

let replaceCellIfPossible (teams: TeamTracker) (targetLen: int) (grid: char[,]) y x =
    match getCellNeighboursConnectionStatuses teams targetLen grid y x with
    | B, B, (C | O), (C | O) | (B | O), (B | O), C, C -> '7'
    | (C | O), B, B, (C | O) | C, (B | O), (B | O), C -> 'J'
    | (C | O), (C | O), B, B | C, C, (B | O), (B | O) -> 'L'
    | B, (C | O), (C | O), B | (B | O), C, C, (B | O) -> 'F'
    | (C | O), B, (C | O), B | C, (B | O), C, (B | O) -> '|'
    | B, (C | O), B, (C | O) | (B | O), C, (B | O), C -> '-'
    | _ -> grid[y,x]

let connectTile (teams: TeamTracker) (grid: char[,]) y x ch =
    let rows, cols = Array2D.length1 grid, Array2D.length2 grid
    let u = y * cols + x
    let id yy xx = yy * cols + xx

    match ch with
    | 'F' ->
        if x + 1 < cols then teams.Union(u, id y (x + 1))
        if y + 1 < rows then teams.Union(u, id (y + 1) x)
    | '7' ->
        if x - 1 >= 0 then teams.Union(u, id y (x - 1))
        if y + 1 < rows then teams.Union(u, id (y + 1) x)
    | 'L' ->
        if x + 1 < cols then teams.Union(u, id y (x + 1))
        if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
    | 'J' ->
        if x - 1 >= 0 then teams.Union(u, id y (x - 1))
        if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
    | '|' ->
        if y - 1 >= 0 then teams.Union(u, id (y - 1) x)
        if y + 1 < rows then teams.Union(u, id (y + 1) x)
    | '-' ->
        if x - 1 >= 0 then teams.Union(u, id y (x - 1))
        if x + 1 < cols then teams.Union(u, id y (x + 1))
    | _ -> ()

let rec fillInBlanks targetLen (grid: char[,]) =
    let copy = Array2D.copy grid
    let teams = buildTeams copy
    let rows, cols = Array2D.length1 copy, Array2D.length2 copy
    let mutable changed = true

    while changed do
        changed <- false
        for y in 0 .. rows - 1 do
            for x in 0 .. cols - 1 do
                if copy[y,x] = '.' then
                    let newCell = replaceCellIfPossible teams targetLen copy y x
                    if newCell <> '.' then
                        copy[y,x] <- newCell
                        connectTile teams copy y x newCell
                        changed <- true
    copy

let getPositionFactor y x = 1L + (int64 y) + (1000L * (int64 x))

let priceGrid (grid: char[,]) =
    [ 0 .. Array2D.length1 grid - 1 ]
    |> Seq.fold (fun c y ->
        [ 0 .. Array2D.length2 grid - 1 ]
        |> Seq.fold (fun cc x -> cc + Costs[grid[y,x]] * getPositionFactor y x) c
    ) 0L

let findPossibilitiesOfDamagedCell (teams: TeamTracker) targetLen (grid: char[,]) y x =
    let topCS, rightCS, bottomCS, leftCS = getCellNeighboursConnectionStatuses teams targetLen grid y x

    [ (topCS, "7F-", "LJ|"); (rightCS, "7J|", "LF-"); (bottomCS, "JL-", "F7|"); (leftCS, "LF|", "7J-") ]
    |> List.fold (fun (acc: char list) (cs, blockedChars, connectedChars) ->
           match cs with
           | B -> acc |> List.filter blockedChars.Contains
           | C -> acc |> List.filter connectedChars.Contains
           | _ -> acc
       ) ['F'; 'L'; '7'; 'J'; '|'; '-']

let findPossibilitiesOfDamagedCells (teams: TeamTracker) targetLen (grid: char[,]) =
    Array2D.mapi (fun y x cell -> if cell = '.' then findPossibilitiesOfDamagedCell teams targetLen grid y x else [ cell ]) grid

let checkGrid (targetLen: int) (grid: char[,]) =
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

    match step 0 0 0 U with
    | Incomplete (y, x) -> Incomplete (y, x)
    | Solved l when l = targetLen -> Solved l
    | _ -> Wrong

let rec completeCircuit targetLen grid =
    match checkGrid targetLen grid with
    | Solved _ -> Some grid
    | Wrong -> None
    | Incomplete (y, x) ->
        let teams = buildTeams grid
        let possibilities = findPossibilitiesOfDamagedCells teams targetLen grid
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
                    completeCircuit targetLen (fillInBlanks targetLen copy)))

let getTargetLen (grid: char[,]) =
    let rows, cols = Array2D.length1 grid, Array2D.length2 grid
    let hashCount =
        [ 0 .. rows - 1 ]
        |> Seq.fold (fun c y ->
            [ 0 .. cols - 1 ]
            |> Seq.fold (fun cc x -> cc + (if grid[y,x] = '#' then 1 else 0)) c
        ) 0
    rows * cols - hashCount

let part1 (input: string) = getGrid input |> fillInBlanks 0 |> priceGrid |> string
let part2 (input: string) = getGrid input |> fun g -> fillInBlanks (getTargetLen g) g |> priceGrid |> string

let part1TestExpected = "290521"
let part2TestExpected = "662985"
