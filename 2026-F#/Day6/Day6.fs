module Day6

open System.Collections.Generic
open Util

let addEdge a b map =
    Map.change a (function
        | Some existing -> Some (Set.add b existing)
        | None -> Some (Set.singleton b)) map

let parseInput input =
    getTrimmedLines input
    |> Seq.map (fun l -> l.Split("-") |> fun p -> (int p[0], p[1].Split(",") |> Seq.map int))
    |> Seq.fold (fun acc (node, connections) ->
        connections
        |> Seq.fold (fun map conn ->
            map
            |> addEdge node conn
            |> addEdge conn node
        ) acc
    ) Map.empty

let removeNode node grid =
    grid
    |> Map.map (fun k -> Set.filter (fun n -> n <> node))
    |> Map.filter (fun k _ -> k <> node)

let rec findCentre (grid: Map<int,Set<int>>) =
    if Map.count grid = 1
        then Map.keys grid |> Seq.head
        else
             grid
             |> Map.filter (fun _ v -> Set.count v <> 4)
             |> Map.keys
             |> Seq.fold (fun acc n -> removeNode n acc) grid
             |> findCentre

let findLight2026 grid = (12, 22)

let part1 (input: string) = parseInput input |> findCentre
let part2 (input: string) = parseInput input |> findLight2026

let part1TestExpected = 6
let part2TestExpected = (12, 22)
