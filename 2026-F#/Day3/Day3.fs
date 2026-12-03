module Day3

open Util

let inBounds (rows, cols) (y, x) = y >= 0 && y < rows && x >= 0 && x < cols

let allTrees (grid: char[,]) coords: bool = coords |> Seq.forall (fun (y, x) -> grid[y, x] = '#')

let getTreeCoords (rows, cols) (grid: char[,]) =
    Seq.allPairs [ 0 .. rows - 1 ] [ 0 .. cols - 1 ]
    |> Seq.filter (fun (y, x) -> grid[y,x] = '#')

let generateUprightSquares (rows, cols) treeCoords =
    treeCoords
    |> fun x -> Seq.allPairs x [1 .. (min rows cols) - 1]
    |> Seq.map (fun ((y, x), l) -> [(y, x); (y, x + l); (y + l, x + l); (y + l, x)])

let generateRotatedSquares (rows, cols) treeCoords =
    treeCoords
    |> fun x -> Seq.allPairs x (
        Seq.allPairs [0 .. rows - 1] [0 .. cols - 1]
        |> Seq.filter (fun (dy, dx) -> dy > 0 || dx > 0)
    )
    |> Seq.map (fun ((y, x), (dy, dx)) -> [(y, x); (y + dy, x + dx); (y + dy + dx, x + dx - dy); (y + dx, x - dy)])

let runPart grid squaresGenFn =
    let (rows, cols) = (Array2D.length1 grid, Array2D.length2 grid)

    grid
    |> getTreeCoords (rows, cols)
    |> squaresGenFn (rows, cols)
    |> Seq.filter (Seq.forall (inBounds (rows, cols)))
    |> Seq.filter (allTrees grid)
    |> Seq.map List.sort
    |> Seq.distinct
    |> Seq.length

let part1 (input: string) = runPart (getGrid input) generateUprightSquares
let part2 (input: string) = runPart (getGrid input) generateRotatedSquares

let part1TestExpected = 5
let part2TestExpected = 6
