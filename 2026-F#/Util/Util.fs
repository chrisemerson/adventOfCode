module Util

open System
open System.Collections.Generic

let getTrimmedLines (input: string): string[] =
    input.Split([| "\r\n"; "\n" |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

let getArrayOfNumbers (input: string): int[] = getTrimmedLines input |> Array.map int

let getTrimmedString (input: string): string = input.Trim()

let getGrid (input: string) =
    getTrimmedLines input
    |> Array.map (Seq.map id)
    |> array2D
