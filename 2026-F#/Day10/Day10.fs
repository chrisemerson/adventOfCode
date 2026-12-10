module Day10

open System
open System.Collections.Generic
open Util

let findTiles grid char =
    [for y in 0 .. Array2D.length1 grid - 1 do
         for x in 0 .. Array2D.length2 grid - 1 do
             if grid[y, x] = char then
                 yield (y, x)]

let computeDistances (grid: char[,]) (starts: seq<int * int>) =
    let dists = Array2D.create (Array2D.length1 grid) (Array2D.length2 grid) -1
    let queue = Queue<int * int>()

    for y, x in starts do
        dists[y, x] <- 0
        queue.Enqueue((y, x))

    while queue.Count > 0 do
        let y, x = queue.Dequeue()
        let nextDist = dists[y, x] + 1

        if dists[y - 1, x] = -1 && grid[y - 1, x] <> '#' then
            dists[y - 1, x] <- nextDist
            queue.Enqueue((y - 1, x))
        if dists[y + 1, x] = -1 && grid[y + 1, x] <> '#' then
            dists[y + 1, x] <- nextDist
            queue.Enqueue((y + 1, x))
        if dists[y, x - 1] = -1 && grid[y, x - 1] <> '#' then
            dists[y, x - 1] <- nextDist
            queue.Enqueue((y, x - 1))
        if dists[y, x + 1] = -1 && grid[y, x + 1] <> '#' then
            dists[y, x + 1] <- nextDist
            queue.Enqueue((y, x + 1))

    dists

let solveGrid grid =
    let dists = computeDistances grid (findTiles grid '@')

    findTiles grid 'S'
    |> Seq.sumBy (fun (y, x) -> int64 dists[y, x])

let solveGridSimultaneously grid =
    let shelters = findTiles grid 'S'
    let initRobots = findTiles grid '@'
    let distsToShelter = computeDistances grid shelters

    let maxDistForGrid (robots: (int * int) list) =
        robots |> List.fold (fun maxD (y, x) -> max maxD distsToShelter[y, x]) 0

    let directions = [| (-1, 0); (1, 0); (0, -1); (0, 1) |]

    let openSet = PriorityQueue<(int * int) list * int, int>()
    let bestSteps = Dictionary<(int * int) list, int>()

    openSet.Enqueue((initRobots, 0), maxDistForGrid initRobots)
    bestSteps[initRobots] <- 0

    let mutable result = -1

    while openSet.Count > 0 && result = -1 do
        let robots, steps = openSet.Dequeue()
        let h = maxDistForGrid robots

        if h = 0 then
            result <- steps
        elif steps <= bestSteps[robots] then
            let nextSteps = steps + 1

            for dy, dx in directions do
                let nextRobots =
                    robots
                    |> List.map (fun (y, x) ->
                        let ny, nx = y + dy, x + dx
                        if grid[ny, ncax] <> '#' then (ny, nx) else (y, x))

                match bestSteps.TryGetValue(nextRobots) with
                | true, prevSteps when prevSteps <= nextSteps -> ()
                | _ ->
                    bestSteps[nextRobots] <- nextSteps
                    let priority = nextSteps + maxDistForGrid nextRobots
                    openSet.Enqueue((nextRobots, nextSteps), priority)

    int64 result

let runPart (input: string) solveFn =
    input.Split("\n\n",  StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
    |> Array.map getGrid
    |> Array.map solveFn
    |> Array.fold (*) 1L
    |> string

let part1 (input: string) = runPart input solveGrid
let part2 (input: string) = runPart input solveGridSimultaneously

let part1TestExpected = "48384"
let part2TestExpected = "11424"
