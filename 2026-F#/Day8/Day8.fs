module Day8

open Util

type PasswordParameters = {
    Seed: string
    Start: int64
    Length: int64
}

let parseInput input: PasswordParameters =
    getTrimmedLines input
    |> Seq.fold (fun acc line ->
        match line with
        | t when t.Contains "Seed: " ->
            let parts = t.Split("Seed: ")
            { acc with Seed = parts[1] }
        | t when t.Contains "Password start: " ->
            let parts = t.Split("Password start: ")
            { acc with Start = int64 parts[1] }
        | t when t.Contains "Password length: " ->
            let parts = t.Split("Password length: ")
            { acc with Length = int64 parts[1] }
        | _ -> failwith "Something went wrong parsing the input"
    ) { Seed = ""; Start = 0L; Length = 0L}

let findClosestTriangularNumberLowerThanN n =
    //Triangular number n is n (n + 1) / 2
    let rec find k =
        if (k - 1L) * k / 2L >= n then find (k - 1L)
        elif k * (k + 1L) / 2L < n then find (k + 1L)
        else k

    find 1

let getCharAtPosition passParams (pos: int64) =
    let rec find (i: int64) =
        if i < passParams.Seed.Length then
            passParams.Seed[int i]
        else
            let t = findClosestTriangularNumberLowerThanN (i - int64 passParams.Seed.Length + 1L)
            let prevLen = (int64 passParams.Seed.Length) + (t - 1L) * t / 2L
            let offset = i - prevLen
            let prevI = (2L * t - 2L) - offset
            find prevI

    find pos

let getPassword passParams =
    [ passParams.Start - 1L .. passParams.Start + passParams.Length - 2L ]
    |> Seq.map (getCharAtPosition passParams)
    |> Seq.toArray
    |> System.String

let part1 (input: string) = parseInput input |> getPassword
let part2 (input: string) = parseInput input |> fun x -> { x with Start = x.Start + 100000000000000L } |> getPassword

let part1TestExpected = "dceacbed"
let part2TestExpected = "edebcaac"
