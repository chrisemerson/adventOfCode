module Day3

open Util

let getInputGridSize grid = (Array2D.length1 grid, Array2D.length2 grid)

let getPossibleGridSquaresUpright (rows, cols) =
    Seq.allPairs
        (Seq.allPairs [ 0 .. rows - 1 ] [ 0 .. cols - 1 ])
        [1 .. (min rows cols) - 1]

let getPossibleGridSquaresRotated (rows, cols) =
    Seq.allPairs
        (Seq.allPairs [ 0 .. rows - 1 ] [ 0 .. cols - 1 ])
        [1 .. (min rows cols) - 1]
    |> Seq.map (fun ((y, x), l) -> ((y, x), (y, x), (y, x), (y, x)))

//    |> Seq.map (fun ((r1, r2), (c1, c2)) -> ((c1, r1), (c2, r1), (c2, r2), (c1, r2)))
//    |> Seq.filter isSquareFn

let allTrees (grid: char[,]) ((a, b), (c, d), (e, f), (g, h)): bool =
    grid[a, b] = '#' && grid[c, d] = '#' && grid[e, f] = '#' && grid[g, h] = '#'

let runPart grid getSquaresFn =
    grid
    |> getInputGridSize
    |> getSquaresFn
//    |> Seq.filter (allTrees grid)
//    |> Seq.length

let part1 (input: string) = runPart (getGrid input) getPossibleGridSquaresUpright
let part2 (input: string) = runPart (getGrid input) getPossibleGridSquaresRotated

let part1TestExpected = 5
let part2TestExpected = 6
