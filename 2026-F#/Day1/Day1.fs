module Day1

open System
open Util

let runPart (input: string) sortFn =
    getArrayOfNumbers input
    |> Array.countBy id
    |> sortFn snd
    |> Array.take 3
    |> Array.map fst
    |> Array.reduce (*)

let part1 (input: string) = runPart input Array.sortByDescending
let part2 (input: string) = runPart input Array.sortBy

let part1TestExpected = 186276
let part2TestExpected = 193050
