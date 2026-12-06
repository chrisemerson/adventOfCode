module Day6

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

let setCoord node coords grid =
    Map.change node (function
        | Some (c, _) -> Some (c, Some coords)
        | None -> None) grid

let setTopLeft grid =
    let topLeft = Map.findKey (fun _ (v, _) -> Set.count v = 2) grid
    setCoord topLeft (0, 0) grid

let rec setLeftColumn grid =
    let nodesWithCoords = Map.filter (fun _ (_, c) -> c <> None) grid

    let neighbours, maxYCoord = nodesWithCoords
                                |> Map.toSeq
                                |> Seq.map (fun (_, (n, c)) -> n, snd c.Value)
                                |> Seq.maxBy snd

    match Map.count nodesWithCoords with
    | 1 -> setLeftColumn (setCoord (Set.minElement neighbours) (0, maxYCoord + 1) grid)
    |_ ->
        match (Set.count neighbours) with
        | 2 -> grid
        | 3 -> grid
            // Get grid entries of the neighbour nodes that don't already have coordinates
            |> Map.filter (fun k _ -> neighbours.Contains(k) && not (nodesWithCoords.ContainsKey k))
            |> Map.findKey (fun _ (cx, _) -> Set.count cx <= 3)
            |> (fun nxt -> setLeftColumn (setCoord nxt (0, maxYCoord + 1) grid))
        | _ -> failwith "Something has gone wrong somewhere"

let rec setTopRow grid =
    let nodesWithCoords = Map.filter (fun _ (_, c) -> c <> None) grid
    let topRowNodesWithCoords = Map.filter (fun _ (_, c) -> snd (Option.get c) = 0) nodesWithCoords

    let neighbours, maxXCoord = topRowNodesWithCoords
                                |> Map.toSeq
                                |> Seq.map (fun (_, (n, c)) -> n, fst c.Value)
                                |> Seq.maxBy snd

    match Map.count topRowNodesWithCoords with
    | 1 ->
        let nextNode = neighbours
                       |> Set.filter (fun x -> not (nodesWithCoords.ContainsKey x))
                       |> Set.minElement
        setTopRow (setCoord nextNode (maxXCoord + 1, 0) grid)
    |_ ->
        match (Set.count neighbours) with
        | 2 -> grid
        | 3 -> grid
            // Get grid entries of the neighbour nodes that don't already have coordinates
            |> Map.filter (fun k _ -> neighbours.Contains(k) && not (nodesWithCoords.ContainsKey k))
            |> Map.findKey (fun _ (cx, _) -> Set.count cx <= 3)
            |> (fun nxt -> setTopRow (setCoord nxt (maxXCoord + 1, 0) grid))
        | _ -> failwith "Something has gone wrong somewhere"

let rec fillRestOfGrid grid =
    //Find all nodes without a coordinate that have 2 neighbours WITH coordinates
    let nodesWithoutCoords = Map.filter (fun _ (_, c) -> c = None) grid

    match nodesWithoutCoords.Count with
    | 0 -> grid
    | _ ->
        let noCoordNeighboursWithTwoCoordNeighbours =
            nodesWithoutCoords
            |> Map.filter (fun _ (n, _) -> (Set.filter (fun nn -> snd grid[nn] <> None) n |> Set.count) = 2)

        fillRestOfGrid (Map.fold (
            fun acc k (n, _) ->
                let coordNeighbours = n
                                      |> Set.filter (fun nn -> snd grid[nn] <> None)
                                      |> Set.map (fun nn -> (snd grid[nn]).Value)

                setCoord k (
                    coordNeighbours |> Set.map fst |> Set.maxElement,
                    coordNeighbours |> Set.map snd |> Set.maxElement
                ) acc
            ) grid noCoordNeighboursWithTwoCoordNeighbours)

let addCoordinates grid =
    grid
    |> Map.map (fun _ c -> (c, None))
    |> setTopLeft
    |> setLeftColumn
    |> setTopRow
    |> fillRestOfGrid

let getAllOrientations grid =
    let coords = grid |> Map.values |> Seq.choose snd
    let maxX = coords |> Seq.map fst |> Seq.max
    let maxY = coords |> Seq.map snd |> Seq.max

    let transforms = [
        fun (x, y) -> (x, y)
        fun (x, y) -> (maxY - y, x)
        fun (x, y) -> (maxX - x, maxY - y)
        fun (x, y) -> (y, maxX - x)
        fun (x, y) -> (maxX - x, y)
        fun (x, y) -> (maxY - y, maxX - x)
        fun (x, y) -> (x, maxY - y)
        fun (x, y) -> (y, x)
    ]

    transforms |> Seq.map (fun f -> grid |> Map.map (fun _ (n, c) -> n, Option.map f c))

let findCoordsOfNode node (grid: Map<_, _>) = Option.get(snd grid[node])

let offset (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

let testGrid grid =
    let c1 = findCoordsOfNode 1 grid
    let c2 = findCoordsOfNode 2 grid
    let c3 = findCoordsOfNode 3 grid

    offset c1 c2 = offset (47, 30) (29, 59) && offset c1 c3 = offset (47, 30) (56, 35)

let findLight2026 grid =
    addCoordinates grid
    |> getAllOrientations
    |> Seq.filter testGrid
    |> Seq.head
    |> (fun g ->
        let (x1, y1) = findCoordsOfNode 1 g
        let dx, dy = 47 - x1, 30 - y1
        let x2026, y2026 = findCoordsOfNode 2026 g

        (x2026 + dx, y2026 + dy)
    )

let part1 (input: string) = parseInput input |> findCentre
let part2 (input: string) = parseInput input |> findLight2026 |> (fun x -> sprintf "%A,%A" (fst x) (snd x))

let part1TestExpected = 6
let part2TestExpected = "12,22"
