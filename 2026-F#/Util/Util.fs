module Util

open System

let getTrimmedLines (input: string): string[] =
    input.Split([| "\r\n"; "\n" |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

let getArrayOfNumbers (input: string): int[] = getTrimmedLines input |> Array.map int

let getTrimmedString (input: string): string = input.Trim()

let getGrid (input: string) =
    getTrimmedLines input
    |> Array.map (fun l -> Seq.map id l)
    |> array2D
